let generated name loc =
  { Location.txt = Longident.Ldot ({ txt = Lident "Generated"; loc }, { txt = name; loc }); loc }

let mapper args =
  (match args with
  | ["--log"; path] ->
      Out_channel.with_open_gen [Open_creat; Open_append; Open_text] 0o600 path
        (fun output -> output_string output "rewrite\n")
  | ["--fail"] -> prerr_endline "fixture failure"; exit 17
  | [] -> ()
  | _ -> failwith "unexpected fixture arguments");
  { Ast_mapper.default_mapper with
    expr = (fun mapper expr ->
      let loc = expr.Parsetree.pexp_loc in
      match expr.pexp_desc with
      | Pexp_extension ({ txt = "answer"; _ }, PStr []) ->
          Ast_helper.Exp.constant ~loc (Ast_helper.Const.int 42)
      | Pexp_extension ({ txt = "generated"; _ }, PStr []) ->
          Ast_helper.Exp.ident ~loc (generated "answer" loc)
      | Pexp_extension ({ txt = "broken"; _ }, PStr []) ->
          Ast_helper.Exp.ident ~loc { txt = Lident "missing_value"; loc }
      | _ -> Ast_mapper.default_mapper.expr mapper expr);
    typ = (fun mapper typ ->
      let loc = typ.Parsetree.ptyp_loc in
      match typ.ptyp_desc with
      | Ptyp_extension ({ txt = "generated"; _ }, PStr []) ->
          Ast_helper.Typ.constr ~loc (generated "t" loc) []
      | _ -> Ast_mapper.default_mapper.typ mapper typ);
  }

let check = function Ok value -> value | Error msg -> failwith msg

let contains text substring =
  let rec search i =
    i + String.length substring <= String.length text &&
    (String.starts_with ~prefix:substring (String.sub text i (String.length text - i))
     || search (i + 1))
  in
  search 0

let () =
  match Array.to_list Sys.argv with
  | [_; occ; qbe; stdlib_archive; _] when Filename.basename qbe = "qbe" ->
      let dir = Filename.temp_dir "occ ppx " "" in
      Fun.protect ~finally:(fun () -> Sys_util.rm_rf dir) (fun () ->
        let path = Filename.concat dir in
        let solution = path "answer.ml" in
        let output = path "answer.ssa" in
        Sys_util.write_file solution "let answer = [%answer]\n";
        let rewriter = Filename.quote Sys.executable_name in
        let wire = path "native rewriter" in
        let run = Sys_util.run_cmd ~verbose:false occ in
        let compile args =
          run (["compile"; "--nostdlib"; "-I"; Filename.dirname stdlib_archive] @ args)
        in
        check (run ["build"; "--no-cache"; "tests/ppx_wire.ml"; "-o"; wire]);
        let native_rewriter = Filename.quote wire in
        check (compile ["--ppx"; rewriter; solution; "-o"; output]);
        assert (Sys.file_exists output);

        let log = path "invocations" in
        let logged_rewriter = rewriter ^ " --log " ^ Filename.quote log in
        let implementation = path "main.ml" in
        let interface = path "main.mli" in
        let dependency = path "generated.ml" in
        let executable = path "program" in
        Sys_util.write_file interface "val answer : [%generated]\n";
        Sys_util.write_file implementation
          "let answer = [%generated]\nlet () = print_int answer\n";
        Sys_util.write_file dependency "type t = int\nlet answer = 42\n";
        let dump_file = path "expanded" in
        check (Sys_util.run_cmd ~verbose:false "/bin/sh"
          ["-c"; "log=$1; shift; exec \"$@\" 2>\"$log\""; "occ"; dump_file;
           occ; "build"; "--no-cache"; "--dsource"; "--ppx"; logged_rewriter; "-ppx"; native_rewriter;
           implementation; interface; dependency; "-o"; executable]
          |> Result.map_error (fun msg -> msg ^ "\n" ^ Sys_util.read_file dump_file));
        assert (check (Sys_util.capture_cmd executable []) = "42");
        assert (Sys_util.read_file log = "rewrite\nrewrite\nrewrite\n");
        assert (contains (Sys_util.read_file dump_file) "val answer : Generated.t");

        let bad = path "bad.ml" in
        Sys_util.write_file bad "\n\nlet answer = [%broken]\n";
        (match compile ["--ppx"; rewriter; bad; "-o"; output] with
        | Error message ->
            assert (contains message (bad ^ "\", line 3"));
            assert (contains message "missing_value")
        | Ok () -> failwith "expected a type error");
        (match compile ["--ppx"; rewriter ^ " --fail"; bad; "-o"; output] with
        | Error message ->
            assert (contains message bad);
            assert (contains message "--fail");
            assert (contains message "fixture failure")
        | Ok () -> failwith "expected the PPX to fail"))
  | _ -> Ast_mapper.run_main mapper
