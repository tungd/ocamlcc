# Package-port workstream handoff

State as of the session that ended with the tree-sitter IR analysis
(commits through `ca3f09f`, 20 ahead of origin).  Read this together
with `packages/ports/*/README.md`, which carry per-port details.

## Where things stand

- **47 packages** in `packages/snapshots/default.snap`.  Format test:
  `ninja test_host_ocpkg_format_test` (green).
- All C-stub ports the monorepo needs are done and committed:
  str, eqaf, digestif, sqlite3, curl, yaml, tree-sitter (+ a json
  grammar package the smoke uses).  Pure-OCaml set (WS2) includes
  bos/alcotest, the toffee/matrix/mosaic_ui TUI stack, domainslib,
  webs, zipc, and the earlier batch.
- The ARC runtime gained: the named-value registry
  (`caml_register_named_value`, the compat `caml_named_value` frame
  fix), `ocamlcc_ba_uint8_copy` (foreign bigarray views), and the
  arc-unix termios surface.
- Domainslib's work-stealing race is fixed (61a6ddc, by the runtime
  agent; the write-up is `packages/ports/domainslib/STEALING-RACE.md`).

## The proven port scheme (apply to any remaining C stub)

Every successful port uses the same recipe:

1. **Externals get non-`caml_` names** (`ocaml_<pkg>_*`).  `caml_`-
   prefixed externals require per-symbol registration in
   `lib/ccalls.ml` (arity-checked); unknown ones are compile errors.
   Non-`caml_` names take the generic unregistered-external path
   (link-time resolution, conservative exn handling).
2. **Handles are `ARC_CUSTOM_FOREIGN` boxed pointers** to malloc'd
   handle structs.  `Data_custom_val(v)` must address the boxed word
   itself (`(void *)(uintptr_t)(v)`), so `X_val(v)` macros dereference
   once (`*(struct x_handle **)(uintptr_t)(v)`).  Upstream
   `custom_operations` GC finalizers are dropped; cleanup goes through
   explicit close/delete APIs, optionally plus OCaml-side
   `Gc.finalise` (the runtime implements `caml_final_register`).
3. **CAML macros are stripped**: `CAMLreturn(x)` →
   `{ arc_retain_val(x); return x; }`, `CAMLparam*`/`CAMLlocal*` →
   plain declarations initialised to 0, `CAMLdrop` gone.  WATCH OUT:
   blanket `CAMLreturn` rewriting double-evaluates function-call
   returns (`CAMLreturn(alloc_x(...))` calls alloc_x twice) — the
   tree-sitter port caught 64 such sites at link time.
4. **Callbacks** (`caml_callback*_exn`) become `ocamlcc_apply1` on the
   retained closure with exn-slot capture, encoded as upstream-style
   exception tokens: `Make = (v | 2)`, `Is = ((v & 3) == 2)` (the
   bit-0 encoding collides with immediates; bit-1-on-heap-pointer is
   the correct upstream ABI).
5. **Unboxed externals** (`[@unboxed]`/`[@untagged]`) have no frontend
   support: bind to the `_bc` boxed entry points.
6. **nativeint is a boxed `ARC_CUSTOM_NATIVEINT` block**; unbox by
   reading the block word.
7. **No runtime lock** (`caml_acquire/release_runtime_system` are
   no-ops on ARC); `caml_named_value` works (see the compat frame
   fix); strings store their length in the header's `reserved` field.
8. Recipes: `local ports/<pkg>`, `tree <digest>` (recompute with
   `tools/stage-package.py`'s `tree_hash` after every change),
   `ldflag -l<lib>` for system libs, `cflag ...` for defines,
   flat staged file names (compilation inputs must have no slashes;
   headers may be listed for staging), `wrapped <Name>` with the
   unit's file name matching the wrap name.

## Item 24 (top priority): the tree-sitter facade anon-wrapper over-release

**Symptom**: `Tree_sitter.Language.of_address` returns a box whose
first word is later found rewritten to the box's own address with the
payload shifted to the second word — malloc freelist metadata, i.e.
the box is **prematurely freed** while the OCaml binding still holds
it.  The first accessor then reads freed memory (garbage
version/name/symbol_count; `Parser.create` fails with "incompatible
language version" because the corrupted handle's language pointer is
garbage).

**Evidence chain** (all in `packages/ports/tree_sitter/README.md`):
- The C-side grammar struct is verified correct (pure-C test through
  the `ts_language_*` accessors: version 15, name "json").
- The static-handle test rules out free/reuse of the malloc'd handle.
- A minimal three-package probe (wrapped `ts_probe` + wrapped
  `ts_probe_json` hopping the value across packages, the exact
  tree-sitter shape) PASSES — recreate from the README description.
- The dumped IR (`occ compile <file.ml> -o out.ssa` — the driver emits
  QBE IL directly) shows **main's generated code is correct**: the
  facade dispatch is `load $ocamlcc_global_Tree_sitter` → field 0 →
  field 0's field 0 (the of_address closure) →
  `ocamlcc_apply1_raw(closure, nativeint)` with the argument retained;
  the of_address result is retained before and released after the
  version call.

**Conclusion**: the over-release is inside the facade closure wrappers
— the `ocamlcc_Tree_sitter.anon*` functions in the compiled
`tree_sitter.o` (extract from the package archive
`~/.cache/ocpkg/pkg/*/data/libtree_sitter.a`).  They call the stubs
(`_ocaml_ts_language_of_address`, `_ocaml_ts_language_version`) and
manage their own argument/result lifetimes.

**Next step**: disassemble the anon wrappers (objdump on the extracted
`tree_sitter.o`; the stub symbols are at offsets 0x0 and 0xc8 in
`c0_tree_sitter_stubs.o`, and the version wrapper references
`_ocaml_ts_language_version` from `tree_sitter.o`) and check whether
the argument is released after the stub call in addition to the
caller's release — a double release drops the box to zero exactly as
observed.  Then fix the codegen's wrapper retain/release balance and
re-run the ws3-ts smoke (workspace
`_build/occ-spike/ws3-ts`, probe `/tmp/ws3t_main.ml`).
`sqlite3`'s identical handle scheme works, so whatever the anon
wrappers do wrong is specific to this dispatch shape, not to foreign
boxing generally.

**Blocked by this**: raven binding to its 16 generated grammar packs
(see below).

## WS3 remainder

1. **Raven's grammar packs** (unblocked once item 24 lands).  The
   monorepo generates them at build time:
   `tools/materialize_raven_grammars.py --manifest
   assets/raven/grammars.json --grammar <name>` produces, per grammar
   (javascript, typescript, tsx, python, rust, go, swift, kotlin, java,
   c_sharp, c, cpp, emacs_lisp, gdscript, objc, yaml), a 3-line
   `<name>.ml` (an external returning the language address as a
   nativeint + `Tree_sitter.Language.of_address`), a 9-line
   `caml_<name>.c` stub (ARC adaptation: box the address with
   `ocamlcc_alloc_custom(ARC_CUSTOM_NATIVEINT, ...)` — see
   `packages/ports/tree_sitter_json/tree_sitter_json_stubs.c`), and
   the vendored parser.c/scanner.c (compile as-is with flat includes;
   the materializer already rewrites `tree_sitter/parser.h` →
   `parser.h`).  The build.graph.ninja rules
   (`generated_tree_sitter_*`) need their compile/link steps rewired
   to occ as part of WS6.
2. **webauthn + mirage-crypto-ec** — both blocked on a ctypes port
   (ctypes FFI: struct views, function pointers, closures).  Estimate
   a mini-ctypes backend or hand-written stubs per package; the yaml
   port (opaque wrappers + accessor stubs) is the closest precedent.
   mirage-crypto-rng is pure and ports without this, but hub_auth
   needs ec.

## WS5 — PPX story

The frontend has no PPX support.  Upstream uses
`ppx_deriving_jsont` (and the monorepo may use deriving sexp in
places — the yaml port stripped `[@@deriving sexp]` as unused by the
monorepo API).  Two options, decide by surveying actual monorepo
usage: (a) a source preprocessing step in the build (run ppx against
sources under ocamlfind on the host, feed the expanded source to occ),
or (b) expand the needed derivers ahead of time into committed
sources.  Survey `grep -rn 'deriving\|ppx' /Users/tung/Projects/tungd/code/lib bin`
first.

## WS6 — build code with the sibling toolchain

The default debug and release Ninja graphs in `code` compile `aa`, `rv`,
`atlas`, and `atlas_server` with `occ` through `ocpkg`. The normal
`make install` target installs that AutoAgent executable. Host tools remain
responsible for asset generation and Jsont PPX expansion.

AutoAgent uses Console widgets, Console Input, and the in-repo terminal driver.
Dispatch queues and event sources drive terminal input, providers, servers,
background work, schedules, and serialized Python execution. Raven uses Dispatch
indexing workers. AutoAgent's dependency closure excludes Matrix, Mosaic, Toffee,
Iomux, and Domainslib.

All 83 library and integration suite compile commands use the sibling toolchain.
The Console CLI PTY fixture covers streaming, schedules, pipe output, remote
submit, Hub shutdown, terminal restoration, and isolated tmux scrollback.
The migration plan is `code/docs/plans/2026-11-27-console-libdispatch-rebuild.md`.

## WS7 — whole-graph green

After WS6: `ninja` and `ninja test` on the occ toolchain across the
monorepo.  Expect follow-ups in object dispatch (see the earlier
SIGABRT diagnosis), the TUI stack (mosaic/toffee/matrix already
ported), and any residual borrow-checker interactions.  The domainslib
race fix (61a6ddc) means multi-domain pools should now survive.

## Key gotchas discovered this session

- The stdlib redirects `Callback.register` through
  `CamlinternalSys.register_named_value` (a pure-OCaml table); the
  runtime's `caml_named_value` fallback consults it via the installed
  lookup closure — and must establish its own CAML frame (the
  sqlite3-stubs-without-CAMLparam case).
- libyaml's `yaml_emitter_emit` enqueues and deletes the event itself:
  caller-side event deletes are double frees.  Conversely the parser
  path must delete events between parses (upstream leaked them).
- libcurl's write-callback buffer cannot be an EXTERNAL bigarray view
  (the ARC bigarray release path page-frees NULL-owner backings) —
  hence `ocamlcc_ba_uint8_copy`.
- `errors.ml` in some upstream packages is a generator with top-level
  printing (ocurl); do not stage it.
- ocpkg caches artifacts under `~/.cache/ocpkg` keyed by tree digest;
  after changing a port, refresh the workspace (`ocpkg tidy && ocpkg
  vendor`, or `ocpkg clean --global` if stale cmis leak through).
- Probe workspaces live under
  `/Users/tung/Projects/tungd/code/_build/occ-spike/` (ws3-sqlite3,
  ws3-curl, ws3-yaml, ws3-ts, ws3-ts-probe) and are throwaway.
