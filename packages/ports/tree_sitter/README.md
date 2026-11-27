# tree-sitter port

Vendored from the tree-sitter OCaml binding (tree-sitter 0.1.0, MIT)
with tree_sitter_stubs.c ported to the ARC runtime.

- Parser/tree/query/query-cursor/language handles are
  ARC_CUSTOM_FOREIGN boxed pointers to malloc'd handle structs; the
  upstream custom_operations GC finalizers are replaced by OCaml-side
  Gc.finalise registrations at the handle-creation points
  (Parser.create, Parser.parse_string, Tree.copy, Query.create,
  QueryCursor.create), backed by explicit delete stubs.  TSNode values
  are tree-owned and need no cleanup; the tree cursor also keeps its
  explicit delete.
- nativeint values are boxed ARC_CUSTOM_NATIVEINT blocks on ARC:
  Language.of_address unboxes the address through the block word.
- The vendored tree-sitter C runtime (alloc.c, lexer.c, parser.c,
  query.c, subtree.c, ...) and the public tree_sitter/api.h headers
  compile in-tree with flat include names.

The monorepo generates its own grammar packs
(tools/materialize_raven_grammars.py); this package provides the core
Tree_sitter module they bind to.

## Known limitation: Language handle corruption across the facade

The smoke run corrupts the Language handle between
Language.of_address and the first accessor: at allocation the
ARC_CUSTOM_FOREIGN box holds the malloc'd handle pointer, but when the
accessor receives the value its first word contains the block's own
address with the handle shifted to the second word (observed with
debug prints; the C-side grammar struct itself is verified correct via
the ts_language_* accessors).  The same value crosses the package's
mli boundary, so the corruption is in the frontend's handling of
abstract-type values wrapping custom blocks — same class as the
domainslib work-stealing race (cross-boundary field/borrow lifetime),
not in the stub translation.  Parser/tree/query handles follow the
same path and likely share the issue.
