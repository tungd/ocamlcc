open Result.Syntax

type outcome = Proved | Counterexample of (string * string) list | Unknown of string
type t = {
  solver : string;
  timeout_ms : int;
  cache : string;
  manifest : string;
  fingerprint : string;
  export : string option;
}

let create ~root ~timeout_ms ~export =
  let requested = Option.value ~default:"z3" (Sys.getenv_opt "OCC_Z3") in
  let path = if Filename.is_implicit requested then Sys_util.find_in_path requested
    else Some requested in
  match path with
  | None -> Error "cannot locate Z3 (set OCC_Z3 to the path of the z3 executable)"
  | Some _ when timeout_ms <= 0 -> Error "the proof timeout must be positive"
  | Some solver ->
      Sys_util.io_result (fun () ->
        Unix.access solver [Unix.X_OK];
        let solver = Sys_util.realpath_or_self (Sys_util.absolute_path solver) in
        let verifier = Sys_util.realpath_or_self (Sys_util.executable_path ()) in
        let* cache = Target.cache_dir () in
        let+ solver_hash, verifier_hash =
          Digest_index.with_index ~cache ~workspace:root ~verify:false (fun index ->
            let* solver_hash = Digest_index.file index solver in
            let+ verifier_hash = Digest_index.file index verifier in
            solver_hash, verifier_hash) in
        let fingerprint = Sha256.to_hex solver_hash ^ Sha256.to_hex verifier_hash in
        let shared = Filename.concat cache "proof" in
        let manifest = Filename.concat root ".ocpkg/cache/proof/manifest.txt" in
        {solver; timeout_ms; cache = shared; manifest; fingerprint; export})

let rec retry f =
  match f () with
  | exception Unix.Unix_error (Unix.EINTR,_,_) -> retry f
  | v -> v

(* Z3's own timeout limits search. A separate process deadline also covers
   startup, parsing and model output. Never accept a partial solver response. *)
let wait pid timeout_ms =
  let deadline = Unix.gettimeofday () +. float_of_int timeout_ms /. 1000. in
  let rec poll () =
    match retry (fun () -> Unix.waitpid [Unix.WNOHANG] pid) with
    | 0, _ ->
        let remaining = deadline -. Unix.gettimeofday () in
        if remaining > 0. then begin
          ignore (retry (fun () -> Unix.select [] [] [] (min 0.01 remaining)));
          poll ()
        end else begin
          (try Unix.kill pid Sys.sigkill with Unix.Unix_error (Unix.ESRCH,_,_) -> ());
          ignore (retry (fun () -> Unix.waitpid [] pid));
          None
        end
    | _, status -> Some status
  in poll ()

module Model = struct
  type sexp = Atom of string | List of sexp list
  exception Malformed

  (* The QF_BV/QF_AUFBV encoder only emits simple symbols. Keep nested
     array assignments opaque when reading the requested scalar inputs. *)
  let parse text =
    let length = String.length text in
    let space = function ' ' | '\t' | '\r' | '\n' -> true | _ -> false in
    let rec word i =
      if i = length || space text.[i] || text.[i] = ')' || text.[i] = '(' then i
      else word (i+1)
    in
    let rec read i depth acc =
      if i = length then
        if depth = 0 then List.rev acc, i else raise Malformed
      else match text.[i] with
      | '(' ->
          let body, j = read (i+1) (depth+1) [] in
          read j depth (List body :: acc)
      | ')' -> if depth = 0 then raise Malformed else List.rev acc, i+1
      | c when space c -> read (i+1) depth acc
      | _ -> let j = word i in
          read j depth (Atom (String.sub text i (j-i)) :: acc)
    in fst (read 0 0 [])

  let signed width digits =
    let bits = String.length digits - 2 in
    if bits < 1 || bits > 63 || string_of_int bits <> width ||
       not (String.starts_with ~prefix:"#b" digits)
    then raise Malformed;
    let raw = "0b" ^ String.sub digits 2 bits in
    match Int64.of_string_opt raw with
    | None -> raise Malformed
    | Some value ->
        let k = 64 - bits in
        Int64.to_string (Int64.shift_right (Int64.shift_left value k) k)

  let scalar = function
    | List [Atom "define-fun"; Atom name; List []; Atom "Bool"; Atom ("true"|"false" as b)] ->
        Some (name, b)
    | List [Atom "define-fun"; Atom name; List []; List [Atom "_"; Atom "BitVec"; Atom width]; Atom digits] ->
        Some (name, signed width digits)
    | _ -> None

  let extract inputs output =
    try
      let defs = match parse output with
        | [Atom "sat"; List values] -> List.filter_map scalar values
        | [Atom "sat"] when inputs = [] -> []
        | _ -> raise Malformed
      in
      let+ values = Sys_util.Result_list.map (fun (label, symbol) ->
        match List.assoc_opt symbol defs with
        | Some value -> Ok (label,value)
        | None -> Error ("Z3 did not assign " ^ symbol)) inputs in
      Counterexample values
    with Malformed -> Error "invalid counterexample from Z3"
end

let run t inputs script =
  Sys_util.with_temp_dir "occ-solver-" (fun dir ->
    let file = Filename.concat dir "input.smt2" and log = Filename.concat dir "output" in
    Sys_util.write_file file script;
    let args = [|t.solver;"-smt2";"-model";"-t:" ^ string_of_int t.timeout_ms;file|] in
    let out = Unix.openfile log [Unix.O_WRONLY;Unix.O_CREAT;Unix.O_EXCL;Unix.O_CLOEXEC] 0o600 in
    let pid = Fun.protect ~finally:(fun () -> Unix.close out) (fun () ->
      Unix.create_process t.solver args Unix.stdin out out) in
    let status = wait pid t.timeout_ms in
    let output = String.trim (Sys_util.read_file log) in
    match status, output with
    | None, _ -> Ok (Unknown "solver timeout")
    | Some (Unix.WEXITED 0), "unsat" -> Ok Proved
    | Some (Unix.WEXITED 0), "unknown" -> Ok (Unknown "solver returned unknown")
    | Some (Unix.WEXITED 0), text when String.starts_with ~prefix:"sat" text ->
        Model.extract inputs text
    | Some _, _ -> Error ("invalid solver response: " ^ output))

let export_script ~key ~name ~inputs ~script directory =
  Sys_util.mkdir_p directory;
  let stem = Sys_util.c_identifier name in
  let stem = String.sub stem 0 (min 120 (String.length stem)) in
  let filename = Printf.sprintf "%s-%s.smt2" stem (String.sub key 0 16) in
  let header = Buffer.create 128 in
  Printf.bprintf header "; OCamlCC %s\n; Proof key %s\n" (String.escaped name) key;
  List.iter (fun (label, symbol) ->
    Printf.bprintf header "; %s = %s\n" (String.escaped symbol) (String.escaped label)) inputs;
  Sys_util.write_if_changed (Filename.concat directory filename) (Buffer.contents header ^ script)

let record_manifest manifest ~key ~name =
  let entry = Printf.sprintf "%s %s" key name in
  let existing =
    if Sys.file_exists manifest then
      Sys_util.read_file manifest |> String.split_on_char '\n' |> List.filter (fun s -> s <> "")
    else []
  in
  if not (List.mem entry existing) then begin
    Sys_util.mkdir_p (Filename.dirname manifest);
    let updated = String.concat "\n" (existing @ [entry]) ^ "\n" in
    Sys_util.write_atomic manifest updated
  end

let solve t ~name ~inputs ~smt =
  Sys_util.io_result (fun () ->
    let script = smt ^ "\n(check-sat)\n" in
    let key = Sha256.to_hex (Sha256.string (t.fingerprint ^ script)) in
    Option.iter (export_script ~key ~name ~inputs ~script) t.export;
    Sys_util.mkdir_p t.cache;
    let path = Filename.concat t.cache (key ^ ".proved") in
    let receipt = "unsat\n" ^ key ^ "\n" in
    let cached =
      match Unix.lstat path with
      | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false
      | stat -> stat.st_kind = Unix.S_REG && Sys_util.read_file path = receipt
    in
    if cached then begin
      record_manifest t.manifest ~key ~name;
      Ok (Proved, true)
    end else
      let+ verdict = run t inputs script in
      (match verdict with
       | Proved ->
           Sys_util.write_atomic path receipt;
           record_manifest t.manifest ~key ~name
       | Counterexample _ | Unknown _ -> ());
      verdict, false)
