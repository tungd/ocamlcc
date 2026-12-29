(* The external registry against the sources it describes.

   Arguments: the preprocessed C runtime, then OCaml files declaring
   externals. The names and arities come from those files, so a wrong or
   stale entry cannot be repeated in an expected list here. *)

let failures = ref []
let fail fmt = Printf.ksprintf (fun msg -> failures := msg :: !failures) fmt

let is_ident = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let rec skip_while f s i = if i < String.length s && f s.[i] then skip_while f s (i + 1) else i
let is_space c = c = ' ' || c = '\n' || c = '\t' || c = '\r'

(* The index after the bracket matching the one at [i], and the number of
   commas directly inside it. *)
let matching s i =
  let rec go i depth commas =
    match s.[i] with
    | '(' -> go (i + 1) (depth + 1) commas
    | ')' when depth = 1 -> i + 1, commas
    | ')' -> go (i + 1) (depth - 1) commas
    | ',' when depth = 1 -> go (i + 1) depth (commas + 1)
    | _ -> go (i + 1) depth commas
  in
  go i 0 0

(* name -> parameter count, for each function definition in [s]. *)
let c_definitions s =
  let found = Hashtbl.create 1024 in
  let rec scan i =
    if i < String.length s then
      if not (is_ident s.[i]) then scan (i + 1)
      else begin
        let stop = skip_while is_ident s i in
        let name = String.sub s i (stop - i) in
        let after = skip_while is_space s stop in
        if (String.starts_with ~prefix:"caml_" name || String.starts_with ~prefix:"ocamlcc_" name)
           && after < String.length s && s.[after] = '('
        then begin
          let close, commas = matching s after in
          let next = skip_while is_space s close in
          if next < String.length s && s.[next] = '{' then begin
            let params = String.trim (String.sub s (after + 1) (close - after - 2)) in
            let count = if params = "" || params = "void" then 0 else commas + 1 in
            Hashtbl.replace found name count
          end
        end;
        scan stop
      end
  in
  scan 0;
  found

let quoted_names s =
  String.split_on_char '"' s |> List.filteri (fun i _ -> i land 1 = 1)

(* Every string that is the symbol of an [external] in [s]. *)
let declared_externals s =
  let found = Hashtbl.create 256 in
  let lexbuf = Lexing.from_string s in
  Lexer.init ();
  let rec outside () =
    match Lexer.token lexbuf with
    | Parser.EOF -> ()
    | EXTERNAL -> declaration ()
    | _ -> outside ()
  and declaration () =
    match Lexer.token lexbuf with
    | Parser.EOF -> ()
    | EQUAL -> symbols ()
    | _ -> declaration ()
  and symbols () =
    match Lexer.token lexbuf with
    | Parser.STRING (name, _, _) -> Hashtbl.replace found name (); symbols ()
    | EXTERNAL -> declaration ()
    | EOF -> ()
    | _ -> outside ()
  in
  outside ();
  found

let external_prefixes = [ "caml_"; "arc_unix_"; "arc_h2_"; "unix_" ]

let () =
  let runtime, declarations =
    match Array.to_list Sys.argv with
    | _ :: runtime :: declarations -> runtime, declarations
    | _ -> failwith "usage: externals_test <runtime.i> <declarations.ml>..."
  in
  let defined = c_definitions (Sys_util.read_file runtime) in
  let declared = Hashtbl.create 512 in
  List.iter (fun path ->
    Hashtbl.iter (Hashtbl.replace declared) (declared_externals (Sys_util.read_file path)))
    declarations;
  assert (Hashtbl.length defined > 300 && Hashtbl.length declared > 200);

  let entries = Ccalls.entries () in
  let registered = Hashtbl.create 512 in
  List.iter (fun (name, lowering) -> Hashtbl.replace registered name lowering) entries;
  List.iter (fun (name, lowering) ->
    match lowering with
    | Ccalls.Call { argc; _ } ->
        (match Hashtbl.find_opt defined name with
         | None -> fail "%s is registered as a C call but the runtime does not define it" name
         | Some count when count <> argc ->
             fail "%s is registered with %d arguments but C defines %d" name argc count
         | Some _ -> ())
    | Alias target ->
        (match Hashtbl.find_opt registered target with
         | Some (Ccalls.Call _) -> ()
         | _ -> fail "%s is an alias of %s, which is not a C call" name target)
    | Described ->
        if not (Hashtbl.mem declared name) then
          fail "%s is described but no source declares it" name)
    entries;

  (* A pass that names an external must use one the registry knows. *)
  Array.iter (fun file ->
    if Filename.check_suffix file ".ml" then
      quoted_names (Sys_util.read_file (Filename.concat "lib" file))
      |> List.filter (fun s ->
          String.for_all is_ident s
          && List.exists (fun prefix ->
               String.starts_with ~prefix s && String.length s > String.length prefix)
               external_prefixes)
      |> List.sort_uniq String.compare
      |> List.iter (fun name ->
          if not (Hashtbl.mem registered name) then
            fail "lib/%s names unregistered external %s" file name))
    (let files = Sys.readdir "lib" in Array.sort String.compare files; files);

  match List.rev !failures with
  | [] -> ()
  | messages ->
      List.iter prerr_endline messages;
      Printf.eprintf "%d external registry failures\n" (List.length messages);
      exit 1
