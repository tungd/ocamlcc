# tree-sitter-json port

Vendored from the tree-sitter OCaml binding (tree-sitter 0.1.0, MIT):
the JSON grammar (parser.c, 1095 lines of generated tables) with a
hand-written ARC stub exposing the language address as a boxed
nativeint for Tree_sitter.Language.of_address.

Depends on the tree_sitter port.  Used by the port smoke to exercise
the core parser/tree/query APIs without the monorepo's generated
grammar packs.
