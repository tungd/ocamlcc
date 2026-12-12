# OCamlCC

OCamlCC is a native OCaml toolchain for building applications and libraries.
Write ordinary `.ml` and `.mli` files, use `ocpkg` to lock dependencies and run
tests, and compile with `occ` to a native executable or a library with a C API.

Our long-term goal is to make **formal verification part of everyday OCaml
development**. A developer should be able to specify a property in a module
interface, ask a coding agent to implement it, and check the result independently.
A reviewer should see when a change weakens the specification, even if the
function's type stays the same.

[Quick start](#quick-start) · [Roadmap](.okf/concepts/roadmap.md) ·
[Design](docs/design.md) · [Package guide](packages/README.md)

## Quick start

With the [toolchain bundle](#toolchain-bundle) on your `PATH`, create a
directory for the project. `ocpkg init` writes to the current directory.

```sh
mkdir my-app
cd my-app
ocpkg init my-app
ocpkg run
```

The starter prints `Hello from OCaml!`. Edit `src/main.ml` and run `ocpkg check`
to typecheck without linking. [Structured diagnostics](packages/README.md#check-the-workspace)
are available with `ocpkg check --json`. Use [semantic queries](docs/semantic-tooling.md)
to inspect signatures, trace callers, find affected tests or explore a typed hole.
[Review changes](docs/semantic-review.md) to public APIs, inferred behavior
and contracts with `ocpkg diff HEAD`. Commit `ocpkg.mod` and `ocpkg.lock` to share the dependency selection.

## What works today

- **Native builds.** `occ` uses the OCaml compiler-libs frontend and an embedded
  QBE backend. Build executables, static or shared libraries, and iOS
  XCFrameworks. Generate C headers and shims from supported `.mli` declarations
  with `occ bindgen`. See the [build examples](#usage).
- **Memory and concurrency.** Perceus-style automatic reference counting (ARC)
  reuses uniquely owned blocks and supports opt-in cycle collection. Stackful
  fibers support cooperative tasks, cancellation of waits, and nonblocking I/O
  with kqueue or epoll. See [ARC](.okf/concepts/perceus-arc.md) and
  [fibers](.okf/concepts/wren-fibers.md).
- **Project tooling.** `ocpkg` vendors pinned sources, builds offline from the
  vendor tree, runs tests, and prepares Merlin editor configuration. Native
  [PPX drivers](.okf/concepts/native-ppx.md) run on the host during cross builds.

Use [interface contracts](docs/contracts.md) with `ocpkg test --contracts` to
check preconditions and postconditions at runtime. Debug builds can capture
[source-level exception backtraces](.okf/concepts/exception-backtraces.md).

OCamlCC has its own runtime. `Sys.signal` is a stub. Ephemerons
and closure serialization are unsupported. The [compatibility notes](.okf/concepts/stdlib-compatibility.md)
and [upstream test results](#upstream-standard-library) describe coverage.

## Roadmap

The current work focuses on compiler feedback, semantic tools for editors
and agents, review of API and behavior changes, and formal verification.
Application frameworks and library development are deferred.

[Prove a function](docs/verification.md) against its interface contract with
`ocpkg prove Module.function` and Z3. Use `--target embedded` to look for
31-bit overflow, or `--export proofs` for [replay in Lean](docs/proof-solver.md).
The verifier covers a pure fragment. It reports unsupported code explicitly.

The [roadmap](.okf/concepts/roadmap.md#development-priorities) tracks that
workflow alongside [bounds-check validation](docs/verified-compilation.md),
[integer constant folds](docs/sccp-validation.md) and
[ARC ownership rules](docs/ownership-proofs.md). These checks cover selected
transformations and models. The full native compiler and runtime remain
trusted.

## Build

Source builds use OCaml 5.5.x, Ninja, Python 3.10+, a host C compiler, and
libcurl development headers for `ocpkg`. Ninja compiles the host executables
with `ocamlopt`. The default build supplies a prebuilt host stdlib archive in
`build/stdlib`. Use `--stdlib-dir` to select a prebuilt pack explicitly.

[Ninja](https://ninja-build.org) builds the toolchain and runs the test suites.

```sh
ninja            # QBE, ARC runtime, occ, ocpkg, stdlib and examples
ninja smoke      # compile examples/hello.ml end-to-end and run it
ninja test       # run compiler, package-manager and native end-to-end tests
ninja test_host  # run the host OCaml unit, IR, and driver suites
ninja asan_test  # run ASan+UBSan runtime checks
ninja -t clean   # clean generated build outputs
```

The `ninja test` fixtures include `hello`, `fib`, `tail`, `bools`,
`strings`, `match`, `mutual`, `adt`, `closures`, `loops`, `arrays_bytes`,
`arc_test`, `exn`, `weak_cycle`, `cycle_collect` (trial-deletion cycle
collector), `mod_main` (multi-module `.mli`/`.ml` linking), `stdlib_test`
(core `stdlib/` modules with `arc_delta = 0`), `fiber_test` (Wren coroutines,
cooperative scheduler, abandoned-fiber shadow-stack cleanup, fiber exceptions),
`fiber_io` (non-blocking pipe async I/O via `kqueue`/`epoll`), `qbe_pic_check`
(ARM64/AMD64 PIC GOT/PLT output), `pic_so` (shared library + C host),
`mt_ffi` (8-thread FFI + concurrent cycle collector stress), `tupled_letrec`
(`Tupled` functions and `value let rec`), `primitives_test` (`float`,
`float array`, `Int32`/`Int64`/`Nativeint`, `Printf` numeric formatters),
`bindgen` (`.mli -> .h` C99 shim + `ocamlcc_error_t` host verification),
and `stdlib_runtime` (Marshal malformed-input cleanup/cycles and Bigarray
backing lifetime).

### Build pipeline

1. `vendor/qbe/*.c` → `build/qbe/qbe` (host target selected by
   `tools/gen-config.sh`)
2. `runtime/*.c` → `build/rt/libocamlrt.a`
3. `ocamldep` discovers host OCaml dependencies and Ninja runs `ocamlopt`
   to build `build/bin/occ` and `build/bin/ocpkg`
4. `vendor/ocaml-stdlib/src/` with the `stdlib/` overlay → `build/stdlib/libocamlstdlib.a` and `build/stdlib.sources`
5. `examples/*.ml` → `.ssa` (occ) → `.s` (qbe) → native executable (cc)

## Toolchain bundle

`ninja -j1 dist` creates `build/dist/occ-<os>-<arch>.tar.gz`. Extract it
to a directory of your choice and add its `bin/` directory to `PATH`.

`PREFIX=/path/to/prefix ninja install` installs the same toolchain layout
from a source build. `DESTDIR` optionally stages the installation.
`occ` and `ocpkg` find QBE, the stdlib, the ARC runtime profiles, and the
package snapshot under `lib/occ/` relative to the executable.

Tagged releases are configured to publish macOS ARM64, Linux x86-64, and
Linux ARM64 archives. Download `install.sh` from the release and run
`sh install.sh [tag] [prefix]` to download and verify the matching archive.
The installer defaults to the latest release and `~/.local/occ`. Add the
installation's `bin/` directory to `PATH`.
[GitHub releases](https://github.com/tungd/ocamlcc/releases)

From the [starter project](#quick-start), add a package and rebuild.

```sh
ocpkg add cmdliner
ocpkg build
ocpkg run
```

`add`, `upgrade`, and `vendor` can download package sources. Use
`vendor --offline` to restore packages from local sources or cached
archives. Builds use the recipes in `ocpkg.lock` and the verified vendor
tree, so a newer snapshot can be installed independently of a project.
[Package commands and compatibility checks](packages/README.md)

## Upstream standard library

The pinned OCaml 5.5.0 sources and `lib-*` tests live under
`vendor/ocaml-stdlib/`; `stdlib/overlay/` provides ARC-specific replacements.
The default archive includes the ARC helpers and `Stdlib.Fiber`. The generated
source bundle carries the same inputs for cross-compilation and source-only
installations.

```sh
ninja -j1 stdlib_compat                 # run upstream tests and API regressions against the default archive
python3 tools/stdlib_compat.py --skip-tests
python3 tools/stdlib_regressions.py     # generated lexer/parser and Bigarray/Marshal API tests
python3 tools/stdlib_regressions.py --stock
python3 tools/stdlib_compat.py --reuse-stdlib --tests 'lib-bigarray/*' 'lib-marshal/*'
```

The upstream runner links native tests to the default archive and ARC
runtime. It records every result in `build/stdlib_compat/report.md` and `.json`,
with full command logs. Its exit code reports whether the matrix completed;
consult the report for individual failures and skips. It skips toplevel expect
tests, C-stub tests, and unsupported ocamltest directives. Tests execute in
copied working directories. Repository API regressions return nonzero on failure.

In the [recorded macOS arm64 run](.okf/concepts/stdlib-compatibility.md#verified-coverage-2026-11-17-macos-arm64--ocaml-550)
with OCaml 5.5.0, 68 of 77 standalone upstream tests passed, nine failed,
and the runner skipped 42 additional files. The repository API fixtures can
run against both stock OCaml and OCamlCC.

ARC runs ordinary and last callbacks at
explicit major collections and at function or loop polls once enough allocation
has occurred. An ordinary callback can resurrect the original object. Last
callbacks run after its weak slots clear.

Lexing and Parsing use pure OCaml table interpreters. Bigarray views retain a
shared ARC backing buffer. Marshal reads/writes the standard uncompressed
format, preserves sharing/cycles, and supports Bigarray payloads; functional
values raise `Invalid_argument` even with `Marshal.Closures`. Upstream tests
that require native closure serialization or compression are outside that
implementation scope. See [.okf/concepts/stdlib-compatibility.md](.okf/concepts/stdlib-compatibility.md)
for current coverage and [tests/stdlib/README.md](tests/stdlib/README.md)
for reproducible fixtures.

## Layout

```
bin/          ocamlcc CLI (compile, compile-mli, dump-lambda)
lib/          QBE IL model + printer, Lambda frontend, ANF, ARC pass, codegen
stdlib/       ARC-native core standard library modules
runtime/      ARC runtime, platform adapters, fibers, and OS startup
vendor/qbe/   vendored QBE 1.3 (source drop, built out-of-tree by ninja)
test/         compiler unit/IR/negative test suites (ninja test_host)
examples/     example programs
tests/        expected outputs and C FFI hosts (ninja test / ninja asan_test)
.okf/         OKF knowledge bundle: design, decisions, roadmap
tools/        build helpers
```

## Usage

```sh
build/bin/occ build examples/mod_main.ml examples/mod_lib.ml examples/mod_lib.mli -o build/mod_app
build/bin/occ build --shared --emit-header build/mod_lib.h examples/mod_lib.mli examples/mod_lib.ml -o build/libmod_lib.dylib
build/bin/occ build --target ios-xcframework --nostdlib -I build/stdlib examples/bindgen_lib.mli examples/bindgen_lib.ml -o build/BindgenLib.xcframework
build/bin/occ bindgen examples/bindgen_lib.mli -o build/bindgen_lib.h --shim build/bindgen_lib_shim.c
build/bin/occ compile examples/hello.ml -o build/hello.ssa
build/bin/occ compile --nostdlib -I build/stdlib examples/stdlib_test.ml -o build/stdlib_test.ssa
build/bin/occ compile-mli examples/mod_lib.mli -o build/mod_lib.cmi
build/bin/occ dump-lambda examples/hello.ml
```

On macOS, `occ build --target linux-amd64` or `--target linux-arm64` builds
ELF executables locally with Zig. Both targets also work with `ocpkg build`.
See [Linux cross builds](.okf/concepts/build-pipeline.md#linux-cross-builds) for sysroots and verification.

Ordinary builds use the normal runtime and Stdlib on Linux and macOS. This
includes OS-backed static and shared libraries. Embedded libraries use startup
and platform services supplied by the host or board SDK.
[Runtime profiles](.okf/concepts/platform-abstraction-layer.md#runtime-profiles)

`occ compile-embedded <file.ml> -o <file.c> --emit-header <file.h>` emits C
and a tagged-value ABI header for the Cortex-M subset. Link the generated C
and the embedded runtime sources with the board SDK. Installed toolchains
carry those sources under `lib/occ/embedded/`.
[RP2040 and nRF52840 fixtures](tests/embedded_prototype/README.md)

## Packages

Browse the [default snapshot](packages/snapshots/default.snap) or read the
[package catalog design](.okf/concepts/package-catalog.md). The
[Crunch integration](packages/README.md#crunch-410) shows how an upstream
OCaml application builds with a small Unix adapter. Its [recorded results](packages/evidence/crunch-macos-arm64.json)
cover macOS arm64.
