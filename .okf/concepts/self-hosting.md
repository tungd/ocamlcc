---
type: Concept
title: Self-hosting bootstrap
description: Stage 0 through Stage 3 self-hosting, fixed-point verification, and compiler-only stubs.
tags: [bootstrap, self-hosting, compiler-libs, runtime]
status: draft
generated:
  by: codex/gpt-6
  at: 2026-12-29T05:57:02Z
sources:
  - id: compiler-stubs
    resource: ../bootstrap/stubs/compiler_stubs.c
    title: Compiler-only libzstd and compiler-libs C stubs
  - id: bootstrap-unix
    resource: ../packages/ports/arc-unix/unix.ml
    title: ARC Unix implementation shared by self-hosted occ and ocpkg
  - id: bootstrap-ocpkg
    resource: ../tools/bootstrap-ocpkg.py
    title: Native ocpkg built with the Stage 2 compiler
  - id: fetch-compiler-libs
    resource: ../tools/fetch-ocaml-compiler-libs.py
    title: On-demand SHA-256-pinned OCaml 5.5.0 compiler-libs.common fetcher
  - id: bootstrap-runner
    resource: ../tools/bootstrap.py
    title: Three-stage native build and fixed-point verification
  - id: host-graph
    resource: ../tools/host-ninja.py
    title: Shared OCaml source inventory and dependency scan
---

# Architecture

Self-hosting compiles `ocamlcc` and its entire closure into a standalone native
binary running on `ocamlcc`'s Perceus ARC runtime (zero host OCaml runtime or
tracing GC):

1. **Stage 0** — Ninja and host OCaml 5.5.0 build `build/bin/occ` (uses OCaml
   `ocamlopt` right-to-left evaluation order on tuple/cons arguments such as
   `Translprim.make_params`).
2. **Stage 1** — `stage0` compiles the [canonical stdlib](stdlib-compatibility.md) (80 modules with the ARC
   overlay), the 105-module transitive subset of OCaml
   5.5.0 `compiler-libs.common` (+ 4 `.mli`-only interfaces, fetched on demand
   from a SHA-256-pinned OCaml 5.5.0 release tarball), the ARC Unix port, and
   the compiler sources ordered by the host dependency scan, linking against
   `libocamlrt.a` and compiler-only C
   stubs (`bootstrap/stubs/compiler_stubs.c` + `-lzstd`). Because `ocamlcc`
   emits left-to-right argument evaluation, the Stage 1 binary runs with
   `ocamlcc`'s own left-to-right semantics.
3. **Stage 2** — `stage1` compiles the same sources into `stage2/`.
4. **Stage 3 & fixed point (`ninja bootstrap`)** — `stage2` compiles the
   same modules into `stage3/`, checks bit-for-bit `.ssa` and `.s` equality
   between `stage2` and `stage3`, and validates the Stage 2 compiler
   across `hello`, `fib`, `closures`, `exn`, `mod_main`, `fiber_test`,
   `fiber_io`, `primitives_test`, `bindgen`, and ASan checks.

# Bootstrap artifacts and verification

The fetcher derives the compiler-libs closure of `Compmisc`, `Depend`, and
`Translmod` from the pinned release's `Makefile` and `.depend` files. It
keeps the upstream link order and sorts interfaces by their dependencies.
Compiler-libs and the stdlib runner share the `.depend` parser and
dependency traversal. The compiler-libs interface sort rejects cycles.
The cached manifest records both orders and can be checked against the
pinned inventory digest without reopening the source tarball.

The host graph generator writes `build/bootstrap/compiler-sources` from the
same `ocamldep` scan and compiler module set used for `host.ninja`. It orders
interfaces before their consumers and implementations before the modules
that link against them.[^host-graph]

The stage and stdlib runners share command logging, interface compilation, and
implementation lowering. The shared compile result records the first failed
phase and the preceding successful phases. Each layer supplies its include
paths, output directory, and formatting for command errors.

In a full run, each stage independently emits SSA and QBE assembly. The
assembler can reuse an object built earlier in that run when its generated
assembly matches byte for byte. The final comparison still checks every
Stage 2 and Stage 3 SSA and assembly file. Stage 2 validation links the
Stage 3 stdlib that Stage 2 already compiled. The multi-module smoke
build uses `occ build --no-cache`.[^bootstrap-runner]

Ninja records the verified build and its output files under
`build/bootstrap/`. Compiler-libs, stdlib, and validation inputs are
recorded in a depfile. The rule uses `restat` because the fetcher can
materialize compiler-libs while the bootstrap is running. Run
`python3 tools/bootstrap.py --stage all` to rebuild all stages explicitly,
or use `--stage verify` to repeat the fixed-point and runtime checks on
existing stages. The standalone runner requires the Stage 0 compiler,
QBE, the runtime archive, and the generated source list from Ninja.

The December 3 macOS run rebuilt the extracted compiler-libs sources,
compared 446 files with zero differences, and passed the Stage 2 examples,
bindgen, and ASan/UBSan checks. It took 8m15s, compared with the earlier
21m03s baseline. Stage 2 reused 79 of 223 assembled objects, and
Stage 3 reused all 223. The next `ninja -j1 bootstrap` reported no work.

After the compiler, runtime, and stdlib consolidation, `ninja -j1 bootstrap`
ran all three stages on macOS and compared 458 Stage 2 and Stage 3 SSA
and assembly files with zero differences. All three stages passed the
compiler smoke tests. Stage 2 also passed the examples, bindgen, and
ASan/UBSan checks. The run with shared ANF queries, QBE assembly commands,
and Marshal buffer growth verified all 458 files again. The Stage 2
package tool also passed the merged PPX and Jsont deriving fixtures.
The bootstrap stub suite passed with the shared ARC Unix port.

After the compiler optimization workstreams on 2026-12-03, the bootstrap
again passed. Stage 2 and Stage 3 matched across all 478 SSA and assembly
files. Each stage built 79 stdlib modules, 104 compiler-libs implementations,
and 55 compiler modules. The Stage 2 smoke, bindgen, and sanitizer fixtures
also passed.

# Embedded C verification

On 2026-12-02, `ninja -j1 bootstrap` completed end-to-end with **446/446
matching Stage 2 and Stage 3 files and 0 differences**, covering `Qbe_embed`,
`Embedded_c`, and `Embedded_bindgen`. Running `sh tests/embedded_prototype/run.sh
build/bootstrap/stage2/occ` passed all four host ASan/UBSan probes (`probe`,
`projection_probe`, `features_probe`, and `bindgen_probe`).
[Stateful embedded library](/concepts/roadmap.md#stateful-embedded-library)

On December 13, the compiler with bounds certificates, integer-fold
validation and native trace instrumentation reached the Stage 2 and Stage 3
fixed point. All 482 compared files matched. Stage 2 examples, bindgen and
sanitizer checks passed.

# Native package tool

`ninja bootstrap_ocpkg` uses Stage 2 `occ` to build the sibling
`build/bootstrap/stage2/ocpkg`. It links the ARC Unix port and the
native libcurl and file-stat adapters. `test_ppx_bootstrap` exercises
binary AST exchange and package preprocessing with these two
executables.[^bootstrap-ocpkg]

Run `ninja -j1 test_language_bootstrap` with Z3 installed or `OCC_Z3` set.
It reruns the workspace diagnostics, semantic navigation, Git review,
automated verification and executable contract tests against the self-hosted
package tool. The suite includes direct caller checks, edited helpers,
imported value contracts, proof changes in Git review and resource
contracts for Curl, SQLite3 and HTTP/2. Its `stage_stdlib_proofs` step checks the
[standard library slice contracts](stdlib-compatibility.md) at 31 and 63 bits
and checks that integer overflow and oversized copies produce counterexamples.
The companion `stage_package_proofs` step checks [package worker and tar
arithmetic](package-catalog.md#package-proofs) under both targets.
`stage_package_callers` checks the implementations that call those helpers
and compares their results after edits to the guards.
A new cache must fingerprint the toolchain before checking
the first unit. The proof solver shares the workspace digest index.

The Ninja-owned package tool build passes `--no-cache`. Ninja tracks the
input files and a newly built Stage 2 compiler changes all unit cache
keys. This avoids recomputing the cache fingerprints during that rebuild.
On December 10, the sequential `bootstrap_ocpkg test_ppx_bootstrap` run
passed the merged PPX and native Jsont fixtures, including a warm package
build and source diagnostics.

Both targets reuse current Stage 2 outputs from Ninja. When Ninja needs to
regenerate those outputs, it runs the full verified bootstrap. The December 3
run passed both the self-hosted PPX and native Jsont checks. The next
`ninja -j1 bootstrap_ocpkg` reported no work.

# Native compiler stack use

The ARC and QBE expression walkers keep allocation-heavy branches in their
own functions. The self-hosted ARM64 compiler exhausted the main native
stack while compiling the generated compiler-libs parser when those branches
shared the recursive dispatch frames. Replaying the same parser command
succeeded after the split at the default macOS stack size.

The native bootstrap compiler reserves a 64 MiB main stack on macOS.
Its Linux compiler-only startup code raises the soft stack limit up to
64 MiB within the existing hard limit. Compiling the compiler's C-call
registry can exceed the default stack during ANF conversion. Executables
that use the standalone ARC runtime keep their platform stack settings.

# Compiler-only stubs & zstd isolation

The self-hosting compiler links `libzstd` through its compiler-only stubs.

- `CamlinternalMarshal` implements `0x8495a6bd` VLQ framing and starts with
  an empty codec slot. The patched compiler-libs `Compression` module
  registers the zstd byte adapters during initialization.
- `bootstrap/stubs/compiler_stubs.c` supplies those adapters,
  `caml_zstd_initialize`, and the other compiler-libs C primitives
  `caml_sys_get_stdlib_dirs`, `caml_sys_time_include_children`, and
  `caml_terminfo_rows`.
- The ARC Unix port supplies the Unix operations used by both self-hosted
  executables. `Sys_util` uses `lstat` and `chmod` to preserve permissions
  when atomically replacing an artifact. `Target` uses `Unix.realpath` to
  resolve canonical toolchain paths. The native and sanitizer bootstrap
  stub tests exercise the writer, path normalization, and errors for missing
  paths through the shared port.

# Runtime boundary principle

Because `ocamlcc` has deterministic Perceus ARC without a tracing GC or
stop-the-world safepoints, non-kernel runtime subsystems (Digest, integer
parse/format, bulk Bytes/String/Array ops, buffered Channels, Marshal, Fiber
scheduler, `Sys`/`Callback`) can live in OCaml, keeping `runtime/` focused on
the irreducible C/asm kernel (`pal_ctx.S`, `pal.c`, ARC allocator/cycle
collector/weak/finalizers, `closure.c`, fiber stack/shadow-stack core, and thin
POSIX/libm/Bigarray primitives).

[^bootstrap-ocpkg]: Stage 2 package-tool build inputs and link recipe.
[^bootstrap-runner]: Fixed-point comparison, object reuse and validation inputs.
[^host-graph]: Shared inventory and interface/implementation dependency order.
