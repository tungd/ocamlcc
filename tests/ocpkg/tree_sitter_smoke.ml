let () =
  let language = Tree_sitter_json.language () in
  let version = Tree_sitter.Language.version language in
  if version <> 15 then failwith (Printf.sprintf "JSON ABI version: %d" version);
  assert (Tree_sitter.Language.name language = "json");
  let parser = Tree_sitter.Parser.create language in
  let source = {|{"value": 42}|} in
  let tree = Tree_sitter.Parser.parse_string parser source in
  let root = Tree_sitter.Tree.root_node tree in
  assert (not (Tree_sitter.Node.has_error root));
  assert (List.mem (10, 12, "number") (Tree_sitter_json.highlight source))
