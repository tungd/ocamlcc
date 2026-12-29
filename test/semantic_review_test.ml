let get = function Ok value -> value | Error e -> failwith e
let includes s needle =
  match Str.search_forward (Str.regexp_string needle) s 0 with
  | _ -> ()
  | exception Not_found -> failwith (Printf.sprintf "%S missing from %s" needle s)

let () =
  Compmisc.init_path ();
  Sys_util.with_temp_dir "review" (fun repo ->
    let root = Filename.concat repo "sub project" in
    let path = Filename.concat root "source files/module.ml" in
    let write file = Sys_util.write_file (Filename.concat root file) in
    let git args = get (Sys_util.capture_cmd "git" ("-C" :: repo :: args)) in
    Sys_util.mkdir_p (Filename.dirname path);
    ignore (git ["init"; "-q"]);
    write "ocpkg.mod" "module hello\n";
    write "ocpkg.lock" "lock\n";
    write "source files/module.ml" "let value = 1\nlet removed = 0\n";
    write "script.sh" "exit 1";
    Sys_util.write_file (Filename.concat repo "outside.ml") "let untracked = ()";
    ignore (git ["add"; "--"; "sub project"; "outside.ml"]);
    let revision = git ["write-tree"] in
    Sys_util.write_file path "let value = false\nlet added = 1\n";
    let inspect dir =
      let read name = Sys_util.read_file (Filename.concat dir name) in
      if dir <> root then begin
        assert (read "ocpkg.lock" = "lock\n");
        assert (not (Sys.file_exists (Filename.concat dir "script.sh")));
        assert (not (Sys.file_exists (Filename.concat dir "outside.ml")))
      end;
      let index = Semantic_index.create () in
      let src = Lexing.from_string (read "source files/module.ml") in
      Lexing.set_filename src "module.ml";
      let tree, sg, _, _, _ = Typemod.type_structure (Compmisc.initial_env ()) (Parse.implementation src) in
      Semantic_index.implementation index ~modname:"Module" tree sg;
      Semantic_index.record_contract index ~symbol:"Module.value"
        (if dir = root then "ensures true" else "ensures result >= 0");
      Semantic_index.record_effects index ~symbol:"Module.value" ~raises:(Some (dir = root))
        ~suspends:(if dir = root then None else Some false);
      Ok (index, [])
    in
    let report = get (Semantic_review.run ~root ~revision ~compact:false ~json:true ~inspect) in
    List.iter (includes report) ["\"changes\""; "\"symbol\":\"Module.value\""; "\"kind\":\"api\"";
      "\"before\":\"val value : int\""; "\"after\":\"val value : bool\"";
      "\"symbol\":\"Module.removed\""; "\"symbol\":\"Module.added\""; "\"callers\""; "\"tests\""];
    List.iter (includes report) [
      "\"kind\":\"contract\",\"before\":\"ensures result >= 0\",\"after\":\"ensures true\"";
      "\"kind\":\"raises\",\"before\":\"no\",\"after\":\"may\"";
      "\"kind\":\"suspends\",\"before\":\"no\",\"after\":\"unknown\""];
    assert (Sys_util.read_file path = "let value = false\nlet added = 1\n"))
