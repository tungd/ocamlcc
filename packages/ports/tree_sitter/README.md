# tree-sitter port

Vendored from the tree-sitter OCaml binding (tree-sitter 0.1.0, MIT)
with tree_sitter_stubs.c ported to the ARC runtime.

- The port exchanges native handles through `ARC_CUSTOM_FOREIGN` payloads.
  Parser creation, tree parsing and tree copy register OCaml finalizers. The
  tree cursor exposes explicit deletion, and OCaml node values retain their
  owning trees.
- nativeint values are boxed ARC_CUSTOM_NATIVEINT blocks on ARC:
  Language.of_address unboxes the address through the block word.
- The vendored tree-sitter C runtime (alloc.c, lexer.c, parser.c,
  query.c, subtree.c, ...) and the public tree_sitter/api.h headers
  compile in-tree with flat include names.

The monorepo generates its own grammar packs
(tools/materialize_raven_grammars.py); this package provides the core
Tree_sitter module they bind to.

## JSON grammar smoke

Run `ninja -j1 ocpkg_tree_sitter` to check language metadata, parser creation,
JSON parsing, the root node, and query-based highlighting through the public
interfaces of both packages.

The port previously defined six handle accessors twice. The later definitions
treated the address of the ARC payload as the handle. The payload contains a
pointer to the handle, so the accessors must load that pointer first. Removing
the later definitions fixed the smoke without changing ARC code generation.
