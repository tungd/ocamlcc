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

### Bisect results (for the runtime-side investigation)

Minimal foreign-box probes all PASS in isolation:

- box(make) -> box(read) in one unit, with a static payload: OK.
- The same across an mli boundary: OK.
- The tree-sitter shape (boxed nativeint argument -> deref -> malloc'd
  handle -> foreign box -> read through two indirections), with two
  boxes alive at once: OK.
- The whole probe repeated across two compilation units with an mli,
  with the vendored tree-sitter C runtime linked into the workspace:
  OK (read=42, read2=43, read3=42).

The corruption only appears in the real package context: 18 wrapped
units (-for-pack Tree_sitter), the 60-function stub, and a value
created in the tree_sitter package, returned through the
tree_sitter_json package, and consumed back in tree_sitter.  The
box's word is rewritten to a self-pointer with the payload at +8.

### Freelist identification (updated)

That [self, payload] layout is malloc freelist metadata: the Language
box is FREED (refcount reaches zero) while the OCaml binding still
holds it — the accessor then reads freed memory.  A minimal
three-package probe (wrapped ts_probe + wrapped ts_probe_json hopping
the value across packages, the exact tree-sitter shape) passes, so the
over-release is specific to the real package's call sequence — most
likely the retain/release balance around the external return in
ocamlcc's generated code when the box crosses the wrapped facade.
Next step: dump the generated IR for the failing sequence
(Language.of_address -> binding -> Language.version) and diff the
retain/release pattern against the working three-package probe
(recreate from this description; the throwaway probe packages were
removed from the catalog).

### IR findings (occ compile emits QBE IL directly)

The generated code for the failing sequence was dumped
(occ compile ... -o out.ssa) and main's generated code is CORRECT:

- `Tree_sitter.Language.of_address addr` compiles to a dynamic
  dispatch through the wrapped facade: load
  `$ocamlcc_global_Tree_sitter`, load field 0, load field 0's field 0
  (the of_address closure), then
  `ocamlcc_apply1_raw(closure, nativeint)`.  The nativeint argument is
  retained before the call.
- The of_address result is carried in a register; main retains it
  before the version call and releases it after
  (`arc_retain(l %capp.66)` ... `arc_release(l %capp.66)` around
  `ocamlcc_apply1_raw(version_closure, %capp.66)`).

So the over-release is inside the facade closure wrappers themselves
(the `ocamlcc_Tree_sitter.anon*` functions in the compiled package
object, which call the stubs and appear to manage their own
argument/result lifetimes).  Next: disassemble those anon wrappers and
check whether the argument is released after the stub call in addition
to the caller's release — the double release would drop the box to
zero exactly as observed.
