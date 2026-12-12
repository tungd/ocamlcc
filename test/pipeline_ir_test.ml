(* End-to-end Pipeline -> QBE IL unit/IR tests. *)

let has_substr ~sub s =
  let sl = String.length sub in
  let n = String.length s in
  if sl = 0 then true
  else if sl > n then false
  else
    let rec go i =
      if i > n - sl then false
      else if String.sub s i sl = sub then true
      else go (i + 1)
    in
    go 0

let compile ?(emit_entry = true) name src =
  Pipeline.compile_source
    { (Pipeline.Request.create ~filename:(name ^ ".ml") ~modname:(String.capitalize_ascii name)) with
      nopervasives = true; nostdlib = true; emit_entry } src

let check_il name ?emit_entry src needles =
  match compile ?emit_entry name src with
  | Error msg ->
      Printf.printf "%s: FAIL compile error: %s\n" name msg;
      false
  | Ok { Pipeline.Output.ssa = il; _ } ->
      let missing = List.filter (fun n -> not (has_substr ~sub:n il)) needles in
      if missing = [] then begin
        Printf.printf "%s: PASS\n" name;
        true
      end
      else begin
        Printf.printf "%s: FAIL missing [%s]\n" name
          (String.concat "; " missing);
        false
      end

let check_streamed_ssa () =
  let expect = function Ok value -> value | Error message -> failwith message in
  Sys_util.with_temp_dir "pipeline-ssa-" (fun dir ->
    let filename = Filename.concat dir "streamed.ml" in
    let ssa = Filename.concat dir "streamed.ssa" in
    let output = Pipeline.Destination.File ssa in
    let request =
      { (Pipeline.Request.create ~filename ~modname:"Streamed") with
        debug_info = true; export_policy = Seal }
    in
    Sys_util.write_file filename "let f (n : int) = n + 4\nlet s = \"hello\"\n";
    let expected = expect (Pipeline.compile_file request) in
    let written = expect (Pipeline.compile_file_to ~output request) in
    assert (written.exports = expected.exports);
    assert (expected.exports <> []);
    List.iter (fun (_, (exported : Anf.imported_function)) ->
      assert (has_substr ~sub:("$" ^ exported.symbol ^ "(") expected.ssa)) expected.exports;
    assert (Sys_util.read_file ssa = expected.ssa);
    Sys_util.write_file ssa "existing output";
    let before_emit _ = raise (Sys_error "cannot publish exports") in
    assert (Pipeline.compile_file_to ~before_emit ~output request = Error "cannot publish exports");
    assert (Sys_util.read_file ssa = "existing output");
    Sys_util.write_file filename "let f =";
    assert (Result.is_error (Pipeline.compile_file_to ~output request));
    assert (Sys_util.read_file ssa = "existing output"))

let check_unicode_exports () =
  let request =
    { (Pipeline.Request.create ~filename:"uchar.ml" ~modname:"Stdlib__Uchar") with
      export_policy = Collect }
  in
  match Pipeline.compile_source request {|
    let is_valid i = (0 <= i && i <= 0xD7FF) || (0xE000 <= i && i <= 0x10FFFF)
    let of_int i = if is_valid i then i else invalid_arg "not a Unicode scalar value"
  |} with
  | Error message -> failwith message
  | Ok output ->
      let validations = List.filter_map (fun (_, (fn : Anf.imported_function)) ->
        fn.unicode_validation) output.exports in
      assert (List.mem Anf.Unicode_test validations && List.mem Anf.Unicode_check validations)

let check_prepared_tree_lifetime () =
  Sys_util.with_temp_dir "pipeline-ppx-" (fun dir ->
    let path = Filename.concat dir "prepared.ml" in
    Sys_util.write_file path "let answer = 42\n";
    let weak = Weak.create 1 in
    let check prepared =
      let snapshot () =
        match Ppx.Prepared.implementation prepared path with
        | Ok (Some ast) -> Weak.set weak 0 (Some ast)
        | Ok None -> failwith "missing prepared implementation"
        | Error message -> failwith message
      in
      snapshot ();
      Gc.full_major ();
      assert (Weak.get weak 0 = None);
      Sys.remove path;
      match Ppx.Prepared.implementation prepared path with
      | Ok (Some _) -> Ok ()
      | Ok None -> Error "missing staged implementation"
      | Error _ as error -> error
    in
    let specs = [{ Ppx.prog = "cp"; args = [] }] in
    match Ppx.Prepared.with_load ~specs ~dump_source:false [path] check with
    | Ok () -> ()
    | Error message -> failwith message)

let () =
  check_streamed_ssa ();
  check_unicode_exports ();
  check_prepared_tree_lifetime ();
  let ok1 =
    check_il "tail_loop_and_entry"
      "external ( + ) : int -> int -> int = \"%addint\"\n\
       external ( - ) : int -> int -> int = \"%subint\"\n\
       external ( <= ) : 'a -> 'a -> bool = \"%lessequal\"\n\
       let rec sum acc n = if n <= 0 then acc else sum (acc + n) (n - 1)\n\
       let res = sum 0 10"
      [ "export function $ocamlcc_module_init()";
        "export function $ocamlcc_init_Tail_loop_and_entry()";
        "@loop";
        "phi " ]
  in
  let ok2 =
    check_il "mod_no_entry" ~emit_entry:false
      "let id x = x"
      [ "export function $ocamlcc_init_Mod_no_entry()";
        "export data $ocamlcc_global_Mod_no_entry" ]
  in
  let ok2_no_main =
    match compile ~emit_entry:false "mod_no_entry2" "let id x = x" with
    | Ok { Pipeline.Output.ssa = il; _ } when not (has_substr ~sub:"ocamlcc_module_init" il) ->
        Printf.printf "mod_no_entry_omits_init: PASS\n";
        true
    | _ ->
        Printf.printf "mod_no_entry_omits_init: FAIL\n";
        false
  in
  let ok3 =
    check_il "closure_arc_and_exn"
      "external ( + ) : int -> int -> int = \"%addint\"\n\
       external raise : exn -> 'a = \"%raise\"\n\
       exception Boom of int\n\
       let make_adder x = fun y -> x + y\n\
       let f = make_adder 5\n\
       let v = try raise (Boom 1) with Boom n -> f n"
      [ "call extern $arc_alloc(";
        "call extern $ocamlcc_uncaught_exception(";
        "call extern $ocamlcc_apply1_raw(" ]
  in
  let ok4 =
    match
      Pipeline.compile_source
        { (Pipeline.Request.create ~filename:"alias_test.ml" ~modname:"Alias_test") with
          nopervasives = true; nostdlib = true; no_alias_deps = true; nolabels = true;
          emit_entry = false }
        "module Unresolved = Nonexistent_module\n\
         external ( + ) : int -> int -> int = \"%addint\"\n\
         let add x y = x + y"
    with
    | Ok { Pipeline.Output.ssa = il; _ } when has_substr ~sub:"export function $ocamlcc_init_Alias_test()" il
      ->
        Printf.printf "no_alias_deps_and_nolabels: PASS\n";
        true
    | Ok _ ->
        Printf.printf "no_alias_deps_and_nolabels: FAIL missing init\n";
        false
    | Error msg ->
        Printf.printf "no_alias_deps_and_nolabels: FAIL %s\n" msg;
        false
  in
  exit (if ok1 && ok2 && ok2_no_main && ok3 && ok4 then 0 else 1)
