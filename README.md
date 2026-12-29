# OCamlCC

OCamlCC compiles ordinary OCaml `.ml` and `.mli` files to native applications
and libraries. It uses the OCaml 5.5 frontend, an embedded QBE backend and
a runtime with automatic reference counting (ARC).

**Use `ocpkg` inside a project** to inspect typed code, build, test and
review changes. **Use `occ` directly** to compile files, inspect intermediate
code or generate C bindings. Both developers and coding agents can use the
same CLI. Declare a property in an interface and get a source warning
when the compiler finds a violation or cannot establish the property.

Our priorities are safety, predictable memory use and efficient use of
tokens and disk space. The compiler should explain a change with minimal
context, share unchanged build artifacts across worktrees and keep
execution fast enough for the application.

[Quick start](#quick-start) · [Compared with stock OCaml](#compared-with-stock-ocaml) ·
[Agent workflow](#agent-workflow) · [Example proof](#example-proof) ·
[Build the toolchain](#build) · [Roadmap](#roadmap)

## Quick start

Put the [toolchain bundle](#toolchain-bundle) on your `PATH`, or
[build from source](#build). For a **new** project, start in an empty
directory. `ocpkg init` writes to the current directory.

```sh
mkdir my-app
cd my-app
ocpkg init my-app
ocpkg check
ocpkg run
```

The starter prints `Hello from OCaml!`. Edit `src/main.ml` and commit
`ocpkg.mod` and `ocpkg.lock` with your sources. For an existing project,
start with the [agent workflow](#agent-workflow).

## Compared with stock OCaml

OCamlCC shares the parser, type inference, modules and interfaces of OCaml
5.5. Each backend supports a subset of the resulting program. The table
includes the tools developers commonly pair with the stock compiler.

| Task | Stock OCaml 5.5 and common tools | OCamlCC |
| --- | --- | --- |
| Build | `ocamlc` for bytecode, `ocamlopt` for native code, often driven by Dune | `ocpkg build` for a workspace or `occ build` for files. `occ compile` emits QBE SSA. |
| Resolve packages | opam switch, package metadata and Dune libraries | `ocpkg.mod`, `ocpkg.lock` and vendored sources from a curated [package catalog](packages/README.md). [PPX drivers](.okf/concepts/native-ppx.md) run on the host during cross builds. |
| Typecheck | `ocamlopt -stop-after typing math.ml` with required interfaces on the load path | `ocpkg check --json` checks root modules in dependency order without linking. |
| Inspect code | `ocamlopt -i` prints an inferred interface. Merlin and OCaml-LSP provide typed navigation. | `ocpkg api` shows the public interface. `context`, `impact`, `holes` and `diff` expose typed information as JSON. `ocpkg merlin` prepares editor configuration. |
| Specify behavior | Stock OCaml treats `(*@ ... *)` as a comment. Assertions and tests run on executed paths. | Checks and builds verify declared contracts by default. `--verification error` makes diagnostics fatal. `--contracts` adds runtime checks at module boundaries. |
| Manage memory | Tracing garbage collector | [Perceus-style ARC](.okf/concepts/perceus-arc.md), unique block reuse and opt-in cycle collection |
| Run concurrent work | OCaml 5 domains support parallel execution | Default ARC supports OS threads through `Domain.spawn` and [Domainslib task pools](.okf/concepts/package-catalog.md#domainslib-task-pools). [Fibers](.okf/concepts/wren-fibers.md) cooperate within each thread. |
| Integrate with C | Stock runtime headers, value layout and GC roots | [`occ bindgen`](#usage) generates C headers and shims for supported interfaces. Review ownership and port stubs that depend on the stock GC. |

In the [2026-12-22 comparison](docs/runtime-performance.md#2026-12-22-measurements)
on Apple M4 Pro, OCamlCC used 1.24–2.06 times stock CPU time across five
broader workloads (with less peak memory) and beat stock CPU time on
four of five core kernels. The report includes inputs, raw timings
and separate compilation measurements.

When porting, check dependencies against the catalog and rebuild from source.
Review code that relies on GC timing or the stock C ABI.
The [Domain overlay](stdlib/overlay/domain.ml) provides per-domain DLS slots,
`split_from_parent`, per-domain `at_exit` hooks and live `Domain.count`.
`Sys.signal` is a stub. Ephemerons and closure serialization are unsupported.
See [stdlib compatibility](.okf/concepts/stdlib-compatibility.md)
and [upstream test results](#upstream-standard-library).

## Agent workflow

First identify the workspace. In this **compiler checkout**, use
[Ninja targets](#build). In an **application with `ocpkg.mod`**, run the
commands below from its root. Substitute the real public symbol and manifest
test name for `Math.midpoint` and `midpoint`.

Run `ocpkg build` and `ocpkg test` directly. Let `ocpkg` schedule independent
packages and modules in parallel. Do not wrap these commands in a compiler
lock or wait for unrelated builds.

1. **Establish the baseline.** Run `ocpkg version`, `ocpkg env` and
   `ocpkg verify` to identify the tools and check the lock and vendor tree.
   For missing sources, `ocpkg vendor --offline` uses local sources or
   cached archives. Keep the lock intact unless changing dependencies.
2. **Inspect before editing.** Read the public declaration, contract,
   definition and references. Use the callers and test names from
   `impact` to choose a regression test. For a focused lookup use `ocpkg doc`,
   `ocpkg definition` or `ocpkg references` with the same symbol and `--json`.
   Dynamic dispatch and unresolved paths can hide references.

   ```sh
   ocpkg check --json
   ocpkg api Math --json
   ocpkg context Math.midpoint --json
   ocpkg impact Math.midpoint --json
   ```

3. **Make the smallest testable change.** Reproduce the problem with
   `ocpkg test midpoint`. For an incomplete expression, write `[%hole]` and
   run `ocpkg holes src/math.ml --json` to see its expected type, available
   values and candidate expressions. Replace the hole before checking or
   building. Preserve the contract unless the requested behavior changes.
4. **Check the result.** Typecheck the root without linking, run the
   affected tests, then run the project suite. Check the test count against
   the manifest. Dependencies may compile on a cold check. For specified
   functions, also run the [proof](#example-proof). For a manual scenario,
   `ocpkg run --contracts` checks calls made by the application.

   ```sh
   ocpkg check --json
   ocpkg test --contracts midpoint
   ocpkg test
   ```

5. **Review the change.** In Git, compare the working tree with the intended
   base revision. Use `ocpkg diff HEAD --json` for uncommitted edits and
   `git diff HEAD` for the tracked source patch. Both versions must typecheck with
   the same dependency declarations and lock. Report API, contract and
   inferred effect changes alongside test results and open proof obligations.
   Review contract edits explicitly. A weaker postcondition can make a
   faulty implementation pass.

### Reading CLI results

- Read JSON from stdout and keep stderr and the exit status. A failed
  check or proof can still return useful JSON. Setup errors can occur
  before a report is available.
- [`check`](packages/README.md#check-the-workspace) returns `diagnostics`.
  Lines start at 1 and byte columns at 0. Warning 8 includes a missing
  pattern. Warnings alone can accompany a successful exit.
- [`context`](docs/semantic-tooling.md) reports `effects.raises` and
  `effects.suspends` when available. Read `true` as possible, `false` as
  ruled out by the analysis and `null` as unknown.
- [`diff`](docs/semantic-review.md) returns `changes` with before and after
  values, callers and tests. Verification changes include target width,
  source location, witness inputs and assumptions. Check `verification_notes`
  for unresolved queries even when `changes` is empty.

## Example proof

In the starter project, add this [contract](docs/contracts.md) to
`src/math.mli`. The final clause specifies how to round the midpoint.

```ocaml
val midpoint : int -> int -> int
(*@ r = midpoint low high
    requires 0 <= low <= high
    ensures low <= r <= high
    ensures r - low = (high - low) / 2 *)
```

In `src/math.ml`, start with `let midpoint low high = (low + high) / 2`.
Add `test midpoint test/midpoint_test.ml` on its own line in `ocpkg.mod`.
Create `test/midpoint_test.ml` with this assertion.

```ocaml
let () = assert (Math.midpoint 2 5 = 3)
```

The test passes for those arguments. With [Z3 available](docs/proof-solver.md),
the build warns about a counterexample. The strict
check and explicit proof below both exit with status 1.

```sh
ocpkg test midpoint
ocpkg check --verification error --json
ocpkg prove Math.midpoint --target embedded --json
```

On the 31-bit target, two inputs of `1073741823` make the sum wrap to
`-2`. The result is `-1`. The solver may find a different failing pair.
Keep the specification and change the implementation to compute the
nonnegative distance first.

```ocaml
let midpoint low high = low + (high - low) / 2
```

```sh
ocpkg test --contracts midpoint
ocpkg prove Math.midpoint --target native --json
ocpkg prove Math.midpoint --target embedded --json
```

Z3 proves the repaired function meets its contract on both targets. Inspect
each entry in `obligations` for its `location`, `int_bits`, `status` and
counterexample `inputs`. Native selects 63-bit
arithmetic and embedded selects 31-bit arithmetic. To emit embedded C,
use [`occ compile-embedded`](#usage).

`ocpkg check`, `build`, `run`, `test` and the corresponding `occ` compilation
commands default to `--verification warn`. Use `--verification off` to skip
automatic checks. Capability and resource checks work without Z3. An SMT
obligation with no solver produces an `unknown` diagnostic. Direct callers
can get a diagnostic for a violated precondition even without their own
contract. A caller can use the proven postconditions of a helper.

See [verification](docs/verification.md) for the supported fragment, loop
invariants and proof reuse, and [solver replay](docs/proof-solver.md) for
SMT-LIB export and editable Lean theorems.

## Roadmap

`ocpkg diff` reports changes in verification results, contracts, capabilities,
possible exceptions and fiber suspension. It checks both integer widths by
default. Use `ocpkg diff HEAD --target embedded` for a 31-bit review. A function declaring `needs {}` now gets a warning
if a helper starts reading the filesystem, even with an unchanged signature.
First-party contracts live in `.mli` files. The catalog supplies optional
`.mlc` files for third-party code. See the [implementation plan](docs/verification-plan.md)
for the rationale and coverage.

The [disk usage plan](docs/disk-usage-plan.md) targets the extra space
each worktree consumes, including debug symbols, cached units and test
binaries. It covers safe sharing while multiple agents are working.
See the [roadmap](.okf/concepts/roadmap.md#development-priorities) for
priorities and the evidence behind current features.

The [compiler design](docs/design.md) describes
[bounds-check validation](docs/verified-compilation.md),
[integer constant folds](docs/sccp-validation.md),
[ARC output](docs/arc-validation.md) and
[ARC ownership rules](docs/ownership-proofs.md). These checks cover selected
transformations and models. Source proofs still trust the compiler and runtime.

## Build

Source builds use OCaml 5.5.x, Ninja, Python 3.10+, a host C compiler, and
libcurl development headers for `ocpkg`. Ninja compiles the host executables
with `ocamlopt`. The default build supplies a prebuilt host stdlib archive in
`build/stdlib`. Use `--stdlib-dir` to select a prebuilt pack explicitly.

Run [Ninja](https://ninja-build.org) from the compiler repository root. The exported path
lets you use the local binaries after moving into an application directory.

```sh
ninja toolchain
export PATH="$PWD/build/bin:$PATH"
ninja smoke
```

### Tests for compiler changes

| Change | Command |
| --- | --- |
| Host compiler, IR or driver | `ninja test_host` |
| [Native runtime comparison with stock OCaml](docs/runtime-performance.md) | `ninja toolchain && python3 tools/runtime-bench.py all --pairs 24` |
| Diagnostics, typed queries or review | `ninja ocpkg_check ocpkg_queries ocpkg_review` |
| Contracts or exception traces | `ninja ocpkg_contracts test_exception_backtrace` |
| Compiler, packages and native programs | `ninja test` |
| Runtime memory safety | `ninja asan_test` |
| [Standard library, runtimes, ocpkg, Unix and HTTP ports](docs/library-proofs.md) with Z3 and Clang | `ninja -j1 test_library_proofs` |
| Library checks plus pinned LSQUIC arithmetic and varint interoperability (fetches source on first use) | `ninja -j1 test_owned_proofs` |
| Source, library and compiler proofs with Z3 and Clang | `ninja -j1 test_proofs` |
| Lean preservation and replay with Lean 4 and Z3 | `ninja test_lean` |
| [Self-hosted](.okf/concepts/self-hosting.md) language workflow with Z3 | `ninja test_language_bootstrap` |

Use `OCC_Z3` and `OCC_LEAN` to select solver and prover executables.
`ocpkg env` shows the resolved Z3 path when available.
Ordinary builds require neither. For a [source backtrace](.okf/concepts/exception-backtraces.md),
build with `occ build --debug` and run with `OCAMLRUNPARAM=b`.

Use `ninja -t clean` to remove generated build outputs.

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

`ninja dist` creates `build/dist/occ-<os>-<arch>.tar.gz`. Extract it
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
ninja stdlib_compat                 # run upstream tests and API regressions against the default archive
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

In the [macOS arm64 comparison](.okf/concepts/stdlib-compatibility.md#domain-local-state-and-format-2026-12-20-macos-arm64--ocaml-550)
with OCaml 5.5.0, 72 of 77 standalone upstream tests passed, five failed
(closure marshaling and stock header-size/allocation-word expectations),
and the runner skipped 42 additional files. All 27 repository API
regressions passed on OCamlCC.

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
bin/          occ and ocpkg command-line entry points
lib/          QBE IL model + printer, Lambda frontend, ANF, ARC pass, codegen
stdlib/       ARC-native core standard library modules
runtime/      ARC runtime, platform adapters, fibers, and OS startup
vendor/qbe/   vendored QBE 1.3 (source drop, built out-of-tree by ninja)
test/         compiler unit/IR/negative test suites (ninja test_host)
examples/     example programs
tests/        end-to-end programs, package workspaces, C hosts and proof checks
proofs/       Lean model and bounds-check preservation theorem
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
