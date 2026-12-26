---
type: Concept
title: Ninja build pipeline
description: How Ninja builds the host OCaml tools, vendored QBE, the C runtime, and end-to-end examples.
tags: [build, ninja, ocamlopt, qbe]
status: stable
generated:
  by: codex/1
  at: 2026-12-11T09:38:30Z
sources:
  - id: build-ninja
    resource: ../build.ninja
    title: Top-level ninja build pipeline
  - id: design-doc
    resource: ../docs/design.md
    title: OCaml-QBE design document
stale_after: 2027-02-13
---

# Design

The top-level `build.ninja` drives the build.[^build-ninja]

| Artifact | Rule chain |
|----------|------------|
| `build/qbe/qbe` | `cc -c` each `vendor/qbe/*.c` (amd64 sysv/winabi, arm64/_apple/_apple_ios, rv64, plus `gvn`/`gcm`/`ifopt`) → link. `config.h` is generated out-of-tree by `tools/gen-config.sh` (host default target). |
| `build/rt/libocamlrt.a` | `cc -c -fPIC` `runtime/*.c` (with `main_entry.c` separated from `builtins.c` so `.so`/`.dylib` libraries do not pull `main`) + `runtime/pal_ctx.S` → `ar rcs`. |
| `build/bin/occ` | Ninja compiles the host OCaml units with `ocamlopt` and links the compiler archive against compiler-libs. |
| `build/bin/ocpkg` | Ninja links the package-manager archive, host C stubs, and libcurl. |
| `build/dist/occ-<os>-<arch>.tar.gz` | Package both binaries and the resources they discover under `lib/occ/`. |
| `build/stdlib/libocamlstdlib.a` | `tools/stdlib_compat.py` prepares the pinned upstream library with the ARC overlay, then compiles it with `occ`, QBE and the target C toolchain. |
| `build/stdlib.sources` | The same build publishes the overlay-resolved sources and interface order for the driver’s source fallback. |
| `build/<name>` | `occ compile x.ml -o x.ssa` → `qbe x.ssa > x.s` → `cc x.s libocamlstdlib.a libocamlrt.a`. |
| `build/asan/<name>` | ASan + UBSan (`-fsanitize=address,undefined -fno-sanitize-recover=all`) runtime `build/asan/rt/libocamlrt.a` linked with compiled examples. |

`tools/host-ninja.py` uses `ocamldep` to generate the OCaml edges in
`host.ninja`. The generator also enumerates QBE objects, the native runtime
variants, and example targets from their source lists. Native and sanitizer
fixtures share the output comparison rule. ThreadSanitizer captures both
output streams. Ninja regenerates the
included graph when its inputs change and preserves its timestamp when the
graph stays identical. The same scan emits
the compiler source order for the [self-hosting bootstrap](/concepts/self-hosting.md#bootstrap-artifacts-and-verification).
Host objects and test executables live under `build/host/`.

AddressSanitizer and ThreadSanitizer both track `fiber.h` when building
`closure.c`.

`Target` shares resource lookup between installed toolchains and source
checkouts. Host detection and explicit target aliases use the same table of
QBE targets, operating systems, and architectures. The build driver and
package tool share executable discovery and sorted artifact enumeration.

`ninja smoke` builds and runs `build/hello`. `ninja test` runs the host
OCaml suites, native examples, and `ocpkg` integration tests. Use
`ninja test_host` for the compiler and driver suites and `ninja asan_test`
for sanitizer checks. `ninja test_ppx_bootstrap` exercises
[native PPX](/concepts/native-ppx.md) with the Stage 2 compiler and
package tool. `.github/workflows/ci.yml` runs the
compiler and runtime suites on both Linux (epoll) and macOS (kqueue).
The Linux job installs the libcurl development headers, `pkg-config`, and
Python 3. Both jobs run `ninja -j1 dist_smoke ocpkg_catalog` to verify
the relocated archive and daily-use catalog APIs.

The tagged release workflow runs the package and distribution tests for
macOS ARM64, Linux x86-64, and Linux ARM64 before publishing the archives,
`SHA256SUMS`, and the installer. The publish job runs only in `tungd/ocamlcc`.
`tools/dist.sh --path` supplies the canonical archive path to the smoke
test, including `occ-linux-arm64.tar.gz` on hosts that report `aarch64`.
[Verified bundle behavior](/concepts/package-catalog.md#standalone-bundle)

# Decisions and gotchas

- **QBE jumps never carry arguments** — loop-carried values flow through
  **phi instructions** in a dedicated `@loop` header block, and QBE forbids
  jumping to a function's start block outright. The compiler therefore
  emits `@start → @loop` with per-parameter phis (see
  [compiler-pipeline](/concepts/compiler-pipeline.md)).
- **QBE writes assembly to stdout** — upstream `qbe` has no `-o` flag; the
  pipeline redirects (`qbe x.ssa > x.s`).
- **`ret <val>` requires a return class** — QBE rejects `ret %x` inside
  functions declared without one (`function $f()` implies `rcls == K0`).
  Value-returning functions are declared `function l $f(...)`; the module
  initializer is void.
- **Ninja does not re-tokenize expanded variables** — a variable used in a
  path list must itself be a single path; lists are spelled out inline.
- **Vendored tarballs restore old mtimes** — after re-vendoring QBE, run
  `ninja -t clean` or ninja will happily link stale objects.

The Ninja build provides a temporary `build/bin/ocamlcc` alias for `occ`.

When compiling user projects without `build.ninja`, `occ build`
(`lib/driver.ml`) orchestrates the full pipeline in one command:
topological dependency ordering over `.mli`/`.ml` units via compiler-libs
`Depend` (allowing `.mli`-mediated mutual `.ml` dependencies via Tarjan SCC
condensation), automatic resolution of `ocamlcc`'s own `stdlib.cmi` (from
prebuilt `build/stdlib` on host or compiled from `stdlib.sources` into `work_dir/stdlib`
before user units, passing `--nostdlib` internally unless `--nostdlib` was
explicitly requested), `.cmi`/`.ssa` compilation, optional `.mli -> .h` +
`_shim.c` generation (`lib/c_bindgen.ml`, emitting an umbrella header +
`<stem>_<mod>.h` sub-headers when multiple `.mli`s are passed to `--emit-header`),
`qbe -t <target>` assembly, target C/xcrun/NDK toolchain compilation of
runtime sources and the canonical stdlib (excluding `main_entry.o` for library targets and
hiding internal runtime/stdlib symbols on `--shared` via Darwin
`-exported_symbols_list` / `-unexported_symbols_list` or ELF `--version-script`
/ `--exclude-libs,ALL`), and executable, shared, static, or `.xcframework`
packaging (only emitting/attaching `-headers` for `ios-xcframework` when a `.mli`
is present or `--emit-header` is explicitly passed).

# Persisted export summaries

The canonical stdlib archive ships a versioned `.a.opt` companion.
`compile --emit-opt` emits per-unit records with the SSA. `archive-opt`
combines the records for the archive and writes a `.exports` companion for
each loose object. The archive and object companions carry binary and
interface digests.

`occ build -c` publishes the unit's `.cmi` and `.exports` next to the
output object. The CMI and summary use the OCaml unit name. The summary
records the object basename, including a custom `-o` name. Consumers look up
metadata for the interface the typechecker selected, including interfaces
from `-I` and `--stdlib-dir`. Executable, object, and assembly builds can
consume the prebuilt stdlib archive summary. Loose object packs use the
per-unit companions.

Saturated calls can use the resolved entry, suspension, immediate-result,
and exception effects. Version 3 distinguishes calls that can propagate only
automatic finalizer exceptions. Version 2 records a boolean raising flag. Version 1
summaries are still readable and keep the conservative exception check.
Suspending callbacks retain shadow-stack protection. Partial
applications and calls without matching metadata use closure dispatch.
Persisted entry names identify the implementation and its call facts, so
relinking a previously optimized caller against a changed implementation
requires recompiling the caller. Inline bodies are available through the
in-process summary.

# Executable startup

The executable initializes every explicitly linked implementation once, in dependency order. This includes units whose only effect is registration at startup.

Each unit's generated `ocamlcc_init_<Mod>` first calls `ocamlcc_init_try_enter` on its `ocamlcc_global_<Mod>` slot (`0` uninitialized, `-2` claimed, other value published) and skips initialization if it does not win the claim. Units that mutually reference each other through their `.mli` interfaces recurse into each other's init functions; the runtime treats a same-thread re-entrant call as "already initializing here" (returns `0`, no spin), so the inner unit completes with whichever of its dependencies were initialized before the cycle re-entered. `ocamlcc_init_finish` publishes the unit value — or `0` when `ocamlcc_get_exn()` holds a raised exception, so the failure can be retried — and releases the claim.

# Driver modules

The unit compiler uses one cache lookup and copy path for interfaces and
implementations. Its implementation steps also publish assembly and the
compiled export summary. Later units use the recorded paths to load only
the summaries they actually reference. Package group compilation and
package cache hits publish their interface paths through the same update.
Both build entry points select the prepared PPX tree by the input path and
use the same helper to publish the resulting CMI under the output prefix.
The driver and package manager share source-built stdlib archive assembly
and C shim object naming. Each supplies its existing execution policy for
the native compilation tasks.

`Driver_config` declares the options and defaults re-exported by `Driver`.
The CLI parser fills that record directly. `Native_build_types` declares
the requests re-exported by the linker and runtime builder.
The driver uses one object-cache
path for assembly and C, with a header
scan for C cache keys. `Interface_cache` traverses imported CMI files for
both build entry points. Each caller supplies the lookup rules and sidecars
its compilation mode uses.

`Linker` runs QBE for compiler units, the source-built stdlib, and package
objects. The driver can use embedded QBE or an external executable. Package
assembly uses its resolved external QBE. Package and stdlib archives share
the command for updating members.

`Target` resolves host and cross targets, toolchain commands, resource paths,
and the shared cache root (`Target.cache_dir`: `--cache-dir` → `$OCC_CACHE`
→ `$OCPKG_CACHE` → `$XDG_CACHE_HOME/ocpkg` → `~/.cache/ocpkg`). `Build_mode`
defines `Release` (`-O2`, full optimization, default) and `Debug` (`-O0 -g`,
skipping speculative inlining and bounds-check elision) plus optional DWARF
source-line emission (`-g`/`-g0`). `Build_cache`, `Sha256` (backed by C primitives in `lib/sha256_stub.c`), and
`Digest_index` (backed by `lib/digest_stat.c`) live in `ocamlcc.cmxa` and are
linked into `occ`, `ocpkg`, and bootstrap stages. Both `occ` and `ocpkg` reuse
lock-protected content-addressed caching with stat-indexed digest memoization,
threading `~hasher` through `Interface_cache`, `Stdlib_build`, `Runtime_build`,
`Build_units`, `Driver`, and `Pkg_compile`. The build cache,
stat index, and package locks use the same file-lock helper. `Build_cache`
owns the lock, digest, and data paths for an entry. Native object builds,
package entry objects, and PPX driver and AST caches use its single-file
publication helper. Temporary build
directories share a cleanup helper. Package unit, archive, and binding
cache keys share the sorted dependency-digest fields. `Dep_graph` scans
source dependencies and returns either a flattened topological step list
(`plan_build_order`) or the SCC-condensed dependency DAG (`plan_build_dag`)
for parallel unit scheduling, restoring the caller's compiler-libs dependency
state after each scan. `Digraph` supplies the Tarjan traversal for both
module dependencies and mutual tail-call groups. Its ready queue releases
dependents on completion and serves both the build planner and the package
scheduler. The planner breaks ties by input order. `Linker` owns native
compilation commands, final archive and linker arguments, symbol visibility,
and XCFramework packaging.
`Build_units` compiles the ordered interfaces and implementations with
per-unit `<cache>/occ-unit` caching (keeping executable startup
`ocamlcc_entry.s` separate from module assemblies, omitting `.ssa` intermediates
from cache entries, returning cached `.s` paths directly, and memoizing
`.cmi` import lists per build), threading export facts across fresh and cached units.
`C_bindgen` handles single headers, umbrella headers, and FFI shims. `Driver`
selects the output mode and coordinates unit, assembly (`<cache>/occ-obj`), C
header-tracked (`-MM` → `<cache>/occ-c`), and source-built stdlib/runtime
(`<cache>/stdlib`, `<cache>/runtime`) caching unless `--no-cache` is passed.
(`Stdlib_build` and `Runtime_build` also accept optional parallel runners used
by `ocpkg`.) `test/occ_cache_mode_test.ml` verifies Debug/Release codegen,
`dbgfile`/`dbgloc`, `.file`/`.loc`, cache hits, C header invalidation, and
`--no-cache`.

# Runtime objects

The default (`libocamlrt.a`), ASan, and TSan archives include separate ARC,
slab, cycle, weak and primitive objects. The driver uses the same source
list to build a runtime for a different target or an installed toolchain.

Desktop and POSIX builds always use the unified thread-safe inline-atomic ARC
runtime; the legacy `--single-thread-rc` / `libocamlrt_st.a` profile was
removed (`ef032af`). Target selection uses `arm64_apple_ios` for iOS device
builds so QBE lowers atomic refcounts with baseline ARMv8.0 LL/SC instead of LSE.

# Shared filesystem and process operations

`Sys_util` owns binary file IO, temporary file publication, directory
operations, and direct subprocess invocation for the compiler CLI and driver.
`occ` and `ocpkg` share the helpers for resolving output and workspace paths.
`write_if_changed` keeps an identical file in place and uses a same-directory
rename for new contents. Export summaries use the shared atomic writer.

# Installed driver

`PREFIX=/path/to/prefix ninja install` installs both binaries and the
toolchain resources under `lib/occ/`. It uses the same layout as the
distribution archive, including the prebuilt stdlib and runtime archives
and their sources. Target discovery derives resource paths from the
executable prefix.

# C record field names

Bindgen reserves legal record member names before escaping C and C++ keywords and resolving collisions. The header and conversion shim share the resulting field names.

# Linux runtime compilation

The Linux PAL requests the default glibc interfaces for the monotonic clock,
anonymous mappings and mutex attributes. The libc primitives request GNU
interfaces for `pthread_setname_np` before including headers so strict C11
compilers see the declaration.

# Linux cross builds

`occ build` and `ocpkg build` accept `--target linux-amd64` and
`--target linux-arm64`. On macOS the compiler and QBE run on the host and
emit target assembly. The C driver assembles that output, compiles runtime
sources and C stubs, and links an ELF executable. The native archive tool
packages ELF objects. The Linux targets compile the standard library from
`stdlib.sources` and ARC from the runtime sources. Build cache keys include
the target OS and architecture, the QBE target, and the native tools and
their arguments.

The driver uses target GNU tools when available. With Zig on `PATH`, the
fallback uses `zig cc` and `zig ar` for the corresponding Linux GNU target.
For system dependencies, pass `--sysroot DIR` to select a development tree
for the target distribution and architecture. When GNU cross GCC is absent,
the sysroot form uses `clang`, `ld.lld`, and an ELF archiver (`llvm-ar`, a
target `ar`, or `zig ar`) from `PATH`. The SDK supplies target headers,
startup objects, and shared libraries.

```sh
occ build --target linux-arm64 main.ml model.ml stub.c -o program-linux-arm64
ocpkg build --target linux-amd64 --sysroot /path/to/linux-amd64-sdk
```

`ninja test_linux_cross` builds both Linux architectures and the host
fixture, then compares stdout with `cmp` after running the Linux executables
via Docker on OrbStack. The test exercises direct `occ`, `ocpkg` with C and
Fiber, locked ARC Unix and Jsont packages, and reuse of the host PPX drivers.
`OCC_LINUX_AMD64_SYSROOT=/path/to/linux-amd64-sdk ninja test_linux_cross_sysroot`
exercises target `pkg-config` resolution against zlib. The Linux container
executes the built programs. All compilation in these tests runs locally.

# Missing toolchain executables

The driver returns a diagnostic naming an unavailable external tool, including xcrun when an iOS build runs on a Linux host.

# Generated C headers for Bigarray views

Array1, Array2, Array3, and Genarray bindings embed the common view type
definitions in the generated header.
Their module-prefixed import, inspection and ownership functions use the producing
library’s runtime. An imported handle can be passed directly to a matching typed
OCaml binding. See [memory views](/concepts/memory-views.md).

# Ninja shared-library linkage

The Ninja shared-library rule links libm for the math primitives it includes. Its C host can link the resulting shared library directly on Linux.

# Verified on Linux and macOS (2026-11-18)

The then-current 14 host suites, 26 native checks, 16 ASan/UBSan checks
and installed core-stdlib smoke test passed on Ubuntu 24.04 arm64 with
OCaml 5.5.2 and macOS arm64 with OCaml 5.5.0. The installed macOS driver
also passed the three-module Map.Make(String) registration test.

# Package companion

The [package catalog](/concepts/package-catalog.md) describes the native
`ocpkg` workspace builder. It verifies vendored sources, uses the compiler
pipeline for unit compilation, and invokes QBE and the target C toolchain
directly. The host graph scans the repository's own source directories.

# Debian 12 container image

`Dockerfile` builds `ninja toolchain` in `ocaml/opam:debian-12-ocaml-5.5`,
installs the relocated distribution via `tools/dist.sh --install` with
world-readable permissions (`chmod -R a+rX`), and copies `/usr/local/` into
`debian:bookworm-slim` alongside `build-essential`, `bzip2`, `ca-certificates`,
`libcurl4`, `pkg-config`, and `xz-utils` (zero `opam` in the final image).
`.github/workflows/docker.yml` smoke-tests the image as a non-root user with
`tests/installed_driver.sh` and publishes `ghcr.io/tungd/ocamlcc:debian12-<sha>`
(plus `debian12-<tag>` / `debian12-latest` on default refs, and an optional
`workflow_dispatch` `rev` input for backfilling pinned revisions).
