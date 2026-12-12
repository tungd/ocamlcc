open Result.Syntax

let index ~holes ~tests workspace =
  let index = Semantic_index.create () in
  let rewrite = if holes then Semantic_index.prepare_holes else Fun.id in
  let implementation ~modname (unit : Typedtree.implementation) =
    Semantic_index.implementation index ~modname unit.structure unit.signature
  in
  let on_test ~name ~modname (unit : Typedtree.implementation) =
    let file = !Location.input_name in
    Semantic_index.record_test index ~file ~name;
    Semantic_index.implementation index ~modname:("test:" ^ name ^ "." ^ modname)
      unit.structure []
  in
  let on_test = if tests then Some on_test else None in
  let+ () = Misc.protect_refs [Misc.R (Clflags.keep_docs, true)] (fun () ->
    Workspace.inspect workspace ?on_test ~rewrite
      ~interface:(Semantic_index.interface index) ~implementation ()) in
  index

let run workspace ~json command target =
  let* index = index ~holes:(command = "holes") ~tests:(command = "impact") workspace in
  Semantic_index.query index ~json command target
