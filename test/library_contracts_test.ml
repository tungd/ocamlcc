open Ocpkg_format

let require = function Ok v -> v | Error msg -> failwith msg

let has needle s =
  match Str.search_forward (Str.regexp_string needle) s 0 with
  | _ -> true
  | exception Not_found -> false

let expect_error needle = function
  | Ok _ -> failwith ("expected error containing " ^ needle)
  | Error msg when has needle msg -> ()
  | Error msg -> failwith (Printf.sprintf "expected error containing %S, got %S" needle msg)

let compile_cmi ~dir ~stdlib_dir ~modname ?mli_src ml_src =
  let uncap = String.uncapitalize_ascii modname in
  let ml = Filename.concat dir (uncap ^ ".ml") in
  let output_prefix = Filename.concat dir uncap in
  Sys_util.write_file ml ml_src;
  match mli_src with
  | Some mli_body ->
      let mli = Filename.concat dir (uncap ^ ".mli") in
      Sys_util.write_file mli mli_body;
      ignore (Frontend.compile_interface ~include_dirs:[dir; stdlib_dir] ~nostdlib:true
                ~output_prefix ~filename:mli ~modname mli_body
              |> Result.map_error (fun e -> failwith e.Frontend.msg));
      ml, Some mli
  | None ->
      ignore (Frontend.with_implementation ~include_dirs:[dir; stdlib_dir] ~nostdlib:true
                ~output_prefix ~emit_cmi:true ~filename:ml ~modname ml_src (fun _ _ -> ())
              |> Result.map_error (fun e -> failwith e.Frontend.msg));
      ml, None

let stdlib_dir () =
  let d = Filename.concat (Sys.getcwd ()) "build/stdlib" in
  if Sys.file_exists (Filename.concat d "stdlib.cmi") then d
  else Option.get (Target.prebuilt_stdlib None)

let () =
  let bin_dir =
    if Array.length Sys.argv >= 2 then Filename.dirname Sys.argv.(1)
    else Filename.concat (Sys.getcwd ()) "build/bin"
  in
  let bin_dir =
    if Filename.is_relative bin_dir then Filename.concat (Sys.getcwd ()) bin_dir else bin_dir
  in
  let cur_path = Option.value ~default:"" (Sys.getenv_opt "PATH") in
  Unix.putenv "PATH" (if cur_path = "" then bin_dir else bin_dir ^ ":" ^ cur_path);
  let stdlib = stdlib_dir () in
  Sys_util.with_temp_dir "lib-contracts" (fun root ->
    let cmi_dir = Filename.concat root "cmis" in
    let src_dir = Filename.concat root "src" in
    let pack_dir = Filename.concat root "pack" in
    Sys_util.mkdir_p cmi_dir;
    Sys_util.mkdir_p src_dir;
    Sys_util.mkdir_p pack_dir;

    (* 1. Compile module with explicit .mli (labelled args + abstract type) AND inferred .ml-only module *)
    let _, _ = compile_cmi ~dir:cmi_dir ~stdlib_dir:stdlib ~modname:"Sample"
      ~mli_src:{|
type handle
val open_h : len:int -> handle
val use_h : handle -> bool
val public_fn : int -> int
module Nested : sig type t val use : t -> unit end
|}
      {|
type handle = int
let open_h ~len = len
let use_h h = h > 0
let secret_fn x = x + 1
let public_fn x = secret_fn x
module Nested = struct type t = int let use _ = () end
|}
    in
    let _, _ = compile_cmi ~dir:cmi_dir ~stdlib_dir:stdlib ~modname:"Inferred_only"
      {|
type dim = { rows : int; cols : int }
let compute ~rows x = rows + x
|}
    in

    (* Valid sidecar matching .mli + inferred .ml-only interface *)
    Sys_util.write_file (Filename.concat pack_dir "sample.mlc")
      {|
val open_h : len:int -> handle
(*@ r = open_h len needs {filesystem} *)

val public_fn : int -> int
(*@ r = public_fn x ensures r = x + 1 *)
|};
    Sys_util.write_file (Filename.concat pack_dir "inferred_only.mlc")
      {|
val compute : rows:int -> int -> int
(*@ r = compute rows x needs {} *)
|};
    Sys_util.write_file (Filename.concat pack_dir "sample.Nested.mlc")
      "val use : Nested.t -> unit\n(*@ r = use h borrows {h} *)\n";
    let store =
      Library_contracts.validate_sidecar ~stdlib_dir:stdlib ~include_dirs:[]
        ~hidden_include_dirs:[] ~wrapping:Flat ~exports:[]
        ~package:"sample" ~version:"1.0" ~pack_digest:"deadbeef00001111"
        ~pack_dir ~cmi_dir
      |> require
    in
    assert (Option.is_some (Library_contracts.find store "Sample.open_h"));
    assert (Option.is_some (Library_contracts.find store "Sample.Nested.use"));
    assert (Option.is_some (Library_contracts.find store "Sample.public_fn"));
    assert (Option.is_some (Library_contracts.find store "Inferred_only.compute"));

    (* 2. Missing/private/mismatched/abstract-type-shadowed/label-mismatched sidecars fail at sidecar loc *)
    let check_bad filename content needle =
      Sys_util.with_temp_dir "bad-pack" (fun bad_dir ->
        Sys_util.write_file (Filename.concat bad_dir filename) content;
        let res =
          Library_contracts.validate_sidecar ~stdlib_dir:stdlib ~include_dirs:[]
            ~hidden_include_dirs:[] ~wrapping:Flat ~exports:[]
            ~package:"sample" ~version:"1.0" ~pack_digest:"deadbeef00001111"
            ~pack_dir:bad_dir ~cmi_dir
        in
        expect_error filename res;
        expect_error needle res)
    in
    check_bad "sample.Missing.mlc"
      "val use : int -> unit\n(*@ r = use h borrows {h} *)\n"
      "no exported signature";
    check_bad "sample.Nested.mlc"
      "val use : int -> unit\n(*@ r = use h borrows {h} *)\n"
      "signature mismatch";
    check_bad "sample.mlc"
      "val missing_fn : int -> int\n(*@ r = missing_fn x ensures r = x *)\n"
      "does not exist";
    check_bad "sample.mlc"
      "val secret_fn : int -> int\n(*@ r = secret_fn x ensures r = x *)\n"
      "does not exist";
    check_bad "sample.mlc"
      "val public_fn : int -> bool\n(*@ r = public_fn x needs {} *)\n"
      "signature mismatch";
    check_bad "sample.mlc"
      "val open_h : int -> handle\n(*@ r = open_h len needs {} *)\n"
      "signature mismatch";
    check_bad "sample.mlc"
      "type handle\nval use_h : handle -> bool\n(*@ r = use_h h needs {} *)\n"
      "signature mismatch";

    (* 3. Inline + sidecar identical deduplication vs conflict rejection *)
    let inline_dir = Filename.concat root "inline" in
    let side_match = Filename.concat root "side_match" in
    let side_conflict = Filename.concat root "side_conflict" in
    Sys_util.mkdir_p inline_dir;
    Sys_util.mkdir_p side_match;
    Sys_util.mkdir_p side_conflict;
    let _, mli_path = compile_cmi ~dir:inline_dir ~stdlib_dir:stdlib ~modname:"Dedup"
      ~mli_src:{|
val f : int -> int
(*@ r = f x
    needs {}
    ensures r = x + 1 *)
|}
      "let f x = x + 1\n"
    in
    let inline_store =
      Library_contracts.load_inline_only ~package:"dedup" ~wrapping:Flat ~exports:[]
        ~cmi_dir:inline_dir ~mli_files:[Option.get mli_path]
      |> require
    in
    assert (List.length (Library_contracts.entries inline_store) = 1);
    (* Same contract in sidecar deduplicates cleanly (when merged via load_package/validate) *)
    Sys_util.write_file (Filename.concat side_match "dedup.mlc")
      "val f : int -> int (*@ r = f x ensures r = x + 1 needs {} *)\n";
    let side_store =
      Library_contracts.validate_sidecar ~stdlib_dir:stdlib ~include_dirs:[]
        ~hidden_include_dirs:[] ~wrapping:Flat ~exports:[]
        ~package:"dedup" ~version:"1" ~pack_digest:"0000111122223333"
        ~pack_dir:side_match ~cmi_dir:inline_dir
      |> require
    in
    assert (List.length (Library_contracts.entries side_store) = 1);

    (* 4. load_package: inline dedup/conflict + body capability & value verification + wrapped sidecar *)
    let pool = Pkg_parallel.Pool.create 1 in
    let cache = Filename.concat root "cache" in
    Digest_index.with_index ~cache ~workspace:root ~verify:false (fun index ->
    let tools =
      Pkg_toolchain.prepare ~index ~cache ~target:"host"
        ~cflags:[] ~verbose:false ~pool ()
      |> require
    in
    let empty_scope : Pkg_compile.scope = { visible = []; hidden = []; archives = []; package_keys = [] } in
    let pkg_dir = Filename.concat root "pkg_body" in
    Sys_util.mkdir_p pkg_dir;
    let mli_p = Filename.concat pkg_dir "mylib.mli" in
    let ml_p = Filename.concat pkg_dir "mylib.ml" in
    Sys_util.write_file mli_p
      {|val pure_ok : int -> int
(*@ r = pure_ok x needs {} ensures r = x + 1 *)
val fs_lie : string -> bool
(*@ r = fs_lie p needs {} *)
val now : unit -> float
(*@ r = now u needs {clock} *)
|};
    Sys_util.write_file ml_p
      {|external native_now : unit -> float = "arc_unix_gettimeofday"
let pure_ok x = x + 1
let fs_lie p = Sys.file_exists p
let now () = native_now ()
|};
    let build_cmi_dir = Filename.concat root "pkg_build" in
    ignore (Pkg_compile.compile ~tools ~scope:empty_scope ~wrapping:Flat ~exports:[]
              ~sources:[mli_p; ml_p] ~c_sources:[] ~directory:build_cmi_dir ()
            |> require);
    let conflict_pack = Filename.concat root "conflict_pack" in
    Sys_util.mkdir_p conflict_pack;
    Sys_util.write_file (Filename.concat conflict_pack "mylib.mlc")
      "val pure_ok : int -> int (*@ r = pure_ok x ensures r = x + 2 *)\n";
    let conflict_res =
      Library_contracts.load_package ~tools ~scope:empty_scope ~wrapping:Flat ~exports:[]
        ~package:"mylib" ~version:"0.1" ~pack_digest:"1111222233334444"
        ~pack_dir:conflict_pack ~cmi_dir:build_cmi_dir ~sources:[mli_p; ml_p] ()
    in
    expect_error "mylib.mlc" conflict_res;
    expect_error "conflicts with inline" conflict_res;

    let ok_pack = Filename.concat root "ok_pack" in
    Sys_util.mkdir_p ok_pack;
    Sys_util.write_file (Filename.concat ok_pack "mylib.mlc")
      "val pure_ok : int -> int (*@ r = pure_ok x ensures r = x + 1 needs {} *)\n";
    let checked_store =
      Library_contracts.load_package ~tools ~scope:empty_scope ~wrapping:Flat ~exports:[]
        ~package:"mylib" ~version:"0.1" ~pack_digest:"1111222233334444"
        ~pack_dir:ok_pack ~cmi_dir:build_cmi_dir ~sources:[mli_p; ml_p] ()
      |> require
    in
    let e_pure = Option.get (Library_contracts.find checked_store "Mylib.pure_ok") in
    assert (e_pure.needs_evidence = Some Library_contracts.Proved);
    assert (e_pure.value_evidence = Some Library_contracts.Declared);
    assert (e_pure.assumptions = []);
    let e_lie = Option.get (Library_contracts.find checked_store "Mylib.fs_lie") in
    (match e_lie.needs_evidence with
     | Some (Library_contracts.Unsupported msg) -> assert (has "filesystem" msg)
     | _ -> failwith "expected unsupported broken claim on fs_lie");
    let e_now = Option.get (Library_contracts.find checked_store "Mylib.now") in
    (match e_now.needs_evidence with
     | Some (Library_contracts.Assumed msg) -> assert (has "arc_unix_gettimeofday" msg)
     | _ -> failwith "expected native assumption on now");

    (* 5. Wrapped sidecar (like eqaf) with unmodeled primitives gives Unsupported value evidence *)
    let wrap_dir = Filename.concat root "wrap_src" in
    let wrap_cmi = Filename.concat root "wrap_cmi" in
    let wrap_pack = Filename.concat root "wrap_pack" in
    Sys_util.mkdir_p wrap_dir;
    Sys_util.mkdir_p wrap_pack;
    let wm = Filename.concat wrap_dir "mywrap.ml" in
    let wmi = Filename.concat wrap_dir "mywrap.mli" in
    Sys_util.write_file wmi "val bool_of_int : int -> bool\n";
    Sys_util.write_file wm "let bool_of_int n = let r = ref (n land 1) in !r <> 0\n";
    ignore (Pkg_compile.compile ~tools ~scope:empty_scope ~wrapping:(Wrapped "Mywrap") ~exports:["Mywrap"]
              ~sources:[wmi; wm] ~c_sources:[] ~directory:wrap_cmi ()
            |> require);
    Sys_util.write_file (Filename.concat wrap_pack "mywrap.mlc")
      "val bool_of_int : int -> bool\n(*@ r = bool_of_int n ensures r = (n <> 0) *)\n";
    let wrap_store =
      Library_contracts.load_package ~tools ~scope:empty_scope ~wrapping:(Wrapped "Mywrap") ~exports:["Mywrap"]
        ~package:"mywrap" ~version:"0.10" ~pack_digest:"5555666677778888"
        ~pack_dir:wrap_pack ~cmi_dir:wrap_cmi ~sources:[wmi; wm] ()
      |> require
    in
    let e_w = Option.get (Library_contracts.find wrap_store "Mywrap.bool_of_int") in
    (match e_w.value_evidence with
     | Some (Library_contracts.Unsupported _) -> ()
     | _ -> failwith "expected unsupported value evidence on ref-using wrapped body")))
