let mapper = {
  Ast_mapper.default_mapper with
  expr = (fun mapper expr ->
    match expr.Parsetree.pexp_desc with
    | Pexp_extension ({ txt = "answer"; _ }, PStr []) ->
        Ast_helper.Exp.constant ~loc:expr.pexp_loc (Ast_helper.Const.int 42)
    | _ -> Ast_mapper.default_mapper.expr mapper expr);
}

let () =
  match Array.to_list Sys.argv with
  | [_; occ] ->
      let dir = Filename.temp_dir "occ ppx " "" in
      Fun.protect ~finally:(fun () -> Sys_util.rm_rf dir) (fun () ->
        let source = Filename.concat dir "answer.ml" in
        let output = Filename.concat dir "answer.ssa" in
        Sys_util.write_file source "let answer = [%answer]\n";
        let rewriter = Filename.quote Sys.executable_name in
        match Sys_util.run_cmd ~verbose:false occ
                ["compile"; "--ppx"; rewriter; source; "-o"; output] with
        | Ok () -> assert (Sys.file_exists output)
        | Error msg -> failwith msg)
  | _ -> Ast_mapper.run_main (fun _ -> mapper)
