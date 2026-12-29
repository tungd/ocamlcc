---
type: Design
title: Native package catalog and workspace builder
description: Pinned package metadata, verified vendoring, offline incremental compilation, and the Crunch integration.
status: draft
tags: [packages, supply-chain, build-cache, compatibility]
generated:
  by: codex/gpt-6
  at: 2026-12-29T12:20:22Z
sources:
  - id: disk-plan
    resource: ../../docs/disk-usage-plan.md
    title: Worktree disk use and shared artifact lifetime
  - id: verification-plan
    resource: ../../docs/verification-plan.md
    title: Capability checks, library contracts and resource accounting
  - id: unix-interface
    resource: packages/ports/arc-unix/unix.mli
  - id: open-result
    resource: lib/resource_analysis.ml
  - id: handle-tests
    resource: ../../tests/ocpkg/handle_contracts.py
  - id: sqlite-backup
    resource: ../../packages/contracts/sqlite3/5.4.2/sqlite3.Backup.mlc
  - id: sqlite-ownership
    resource: ../../tests/sqlite3_ownership.py
  - id: http2-tests
    resource: ../../tests/ocpkg/http2_contracts.py
  - id: library-evidence
    resource: ../../lib/library_contracts.ml
  - id: locked-contracts
    resource: lib/ocpkg_format.ml
  - id: unix-buffering
    resource: packages/ports/arc-lwt-unix/lwt_io.ml
  - id: package-arithmetic
    resource: lib/pkg_bounds.mli
  - id: package-callers
    resource: ../../tests/ocpkg/package_callers.py
  - id: worker-slots
    resource: tests/worker_proofs.smt2
  - id: transport-words
    resource: tests/transport_words.smt2
  - id: lsquic-words
    resource: tests/lsquic_words.smt2
  - id: user-design
    resource: conversation:ocamlcc-package-companion-2026-11-18
    title: User-approved direction and ocaml-crunch MVP target
  - id: crunch
    resource: https://github.com/mirage/ocaml-crunch
    title: Upstream ocaml-crunch
  - id: stackage
    resource: https://www.stackage.org/
    title: Tested package snapshots
  - id: mfetch
    resource: https://github.com/robur-coop/mfetch
    title: Source vendoring and locking
  - id: console-release
    resource: https://github.com/samoht/ocaml-console/releases/tag/0.10.1
    title: Upstream Console 0.10.1 release
  - id: console-check
    resource: tests/ocpkg/console_smoke.ml
    title: Console widget and line editor ARC smoke test
  - id: zarith-check
    resource: tests/ocpkg/zarith.sh
    title: Zarith 1.14 native integration fixture
  - id: package-schema
    resource: lib/ocpkg_types.ml
    title: Native package manifest, recipe, and lock schema
---

# Native toolchain

`Pkg_build_types` owns the project, toolchain, compiler, and workspace
records re-exported by their respective modules.

`occ` compiles OCaml to native code with QBE and the ARC runtime. `ocpkg`
manages the project manifest, curated dependency closure, vendor tree,
and incremental builds. Both binaries find their bundled resources
relative to the installation prefix under `lib/occ/`.

# Str match result ownership

Each Str search returns an owned match array. Failed searches allocate a fresh
empty array, and successful searches transfer the array allocated by the matcher.
The package regression exercises repeated successful and failed searches and
checks that ARC live objects return to the warmed baseline.

# Content digests

`Sha256` streams file bytes and hashes directory trees using the existing
package companion's canonical encoding. It orders paths by component and
includes the file digest and executable bit for each regular file.
Symlinks and special files are rejected.

# Text formats

`ocpkg.mod` declares the project kind, entry point, source paths, and direct
requirements. `ocpkg.lock` records the selected catalog digest and resolved
recipes in sorted package order. The line-based
`packages/snapshots/default.snap` catalog includes the Crunch recipes, the
ARC Unix descriptor package, and Astring, Base64, Bytesrw, Cmdliner, Fmt, Jsonm,
Jsont, Logs, Ptime, Re, Tyxml, and Uutf. [ARC Unix compatibility](/concepts/stdlib-compatibility.md#posix-unix-compatibility)
Package names, relative paths, compilation inputs, and SHA-256 values are
validated before they enter the parsed model.
`Ocpkg_types` defines the shared manifest, recipe, and lock schema.[^package-schema]
`Ocpkg_format` re-exports that schema and handles reading and writing the
text formats.

[^package-schema]: The schema contains the validated package name, source
    path, and compilation input types used by the package tool.

## Library contracts

First-party libraries ship contracts in their interfaces. In `arc-unix`,
`openfile` returns a new descriptor, the read and write operations borrow
it, and `close` consumes it. The compiler checks these roles statically.
The raw open call reports a descriptor or a negative error. Resource
analysis follows the sign test on that same result and tracks an owner
only on success, including descriptor zero.[^open-result]
`Unix.gettimeofday` declares the clock capability. Importing `crunch-unix`
instead does not inherit that clause.[^unix-interface][^verification-plan]

The [standard library](stdlib-compatibility.md) provides the slice checks
shared by `arc-unix` and `arc-lwt-unix`. `Lwt_io.read_into` and
`read_into_exactly` validate the whole destination before a refill and
skip input for valid empty slices.[^unix-buffering]

`Unix.socket` also acquires a descriptor on the nonnegative branch.
`bind`, `connect`, `listen` and socket configuration borrow it. The
`nghttp2` port returns a checked, non-null pointer in a session record.
Calls that read or write frames borrow the session and `destroy` consumes
it. A broken constructor or cleanup affects its importing callers.[^http2-tests]

Third-party sources such as Eqaf, Curl and SQLite3 use separate `.mlc`
files. `curl.Multi.mlc` targets the nested signature in `curl.cmi`.
`Library_contracts` checks the installed signatures and keeps the typed
body evidence for each width.[^library-evidence] The lock records
an optional `contracts_pack` with its own digest. A pack-only edit leaves
the source recipe identity unchanged.[^locked-contracts]

An easy handle remains owned by the caller while the multi handle borrows
it. `Sqlite3.prepare` opens a statement while borrowing the database.
`finalize` consumes the statement. The SQLite r2 pack also describes
`Sqlite3.Backup.init` and `finish`. Use `Fun.protect` to finish the backup
even on a failed copy. Both databases must stay open through cleanup.
These proofs remain conditional on the named foreign functions, including
through wrappers.[^sqlite-backup][^handle-tests]

[^handle-tests]: `tests/ocpkg/handle_contracts.py` exercises protected cleanup and conflicts.
[^sqlite-backup]: `packages/contracts/sqlite3/5.4.2/sqlite3.Backup.mlc` describes the backup lifetime.
[^http2-tests]: `tests/ocpkg/http2_contracts.py` mutates the native checks and OCaml wrappers.
[^library-evidence]: `lib/library_contracts.ml` validates submodules and imports typed evidence.
[^unix-interface]: `packages/ports/arc-unix/unix.mli`
[^open-result]: `lib/resource_analysis.ml` checks the typed branch on the native result.
[^verification-plan]: `docs/verification-plan.md` covers package selection and verification.
[^unix-buffering]: `packages/ports/arc-lwt-unix/lwt_io.ml`
[^locked-contracts]: `lib/ocpkg_format.ml` reads and writes pack metadata.

## Package proofs

`ninja -j1 test_package_proofs` checks the package tool's typed offset,
octal, tar padding and PAX boundary functions at both integer widths.
The worker pipe uses the same checked advance for partial writes and
incoming frame boundaries.[^package-arithmetic] `ocpkg_package_callers`
checks eight preconditions in the actual worker and archive code. The
reader checks tar sizes against its existing extraction limit, bounds
the octal accumulator and digit, and checks PAX indices before computing
the end position. Weakening any of the tested guards makes the
corresponding caller proof inconclusive.[^package-callers]

Models check unsigned
frame lengths and the distinction between a borrowed caller slot and a
token acquired from the pool. Failure to create a pipe or fork a child returns the slot. The host
test exhausts file descriptors in a subprocess and verifies both slots
can be used afterwards.[^worker-slots]

The transport checks lower integer helpers from the HTTP/2 and HTTP/3
ports. They cover header budgets, DATA lengths, short writes, timer rounding
and every read of the bounded heartbeat decoder.[^transport-words] `ninja -j1 test_owned_proofs`
also checks the pin used by `webs-http3`. It fetches LSQUIC on first use,
checks four scalar functions and the word prepared by `vint_write` with
Z3, and proves stream ID recovery assuming a network-order copy. A compiled
round trip exercises the copy, LSQUIC reader and connector. The rest of
the upstream protocol stack stays outside these proofs.[^lsquic-words]

[^package-arithmetic]: `lib/pkg_bounds.mli` specifies the functions used by `Pkg_archive` and `Pkg_parallel`.
[^package-callers]: `tests/ocpkg/package_callers.py` checks both widths and mutates three guards.
[^worker-slots]: `tests/worker_proofs.smt2` and `test/pkg_parallel_test.ml`.
[^transport-words]: `tests/transport_words.smt2` and `tests/transport_bounds.c`.
[^lsquic-words]: `tests/lsquic_words.smt2` and `tests/lsquic_varint.c`.

# Host PPX packages

[Native PPX](/concepts/native-ppx.md) adds `kind ppx` path packages, `ppx`
consumer directives, and catalog rewriter recipes. Locks include the
rewriter closure and `ocpkg` compiles it into a reusable host executable.
Applications declare their generated-code runtime packages explicitly.

# Editor configuration

`ocpkg merlin` verifies the workspace lock and vendor tree and reuses the
native dependency planner. It caches workspace interfaces under
`.ocpkg/cache/merlin/` without linking an executable. The generated
`.merlin` files contain the native stdlib, workspace and dependency
interfaces, source paths, and the host PPX commands. Wrapped libraries get
their own scope with their internal alias opened. Consumers see library
exports and load private interfaces through Merlin's hidden build path.
The command preserves hand-written files and reports a conflict if two
different scopes occupy the same source directory.

Use a matching OCaml version and `dot-merlin-reader`, and start OCaml-LSP
with `--fallback-read-dot-merlin`. `ninja ocpkg_merlin_editor` runs
Merlin diagnostics and OCaml-LSP hover against a multi-module workspace
consuming a wrapped path library, locked Jsont, and a native PPX.

# Dispatch queues on macOS

The same C binding also supports stock OCaml for the direct Ninja builds.
Native callbacks acquire the stock runtime and retain closures in generational
roots until callbacks complete or cancellation is delivered.

The local `dispatch` package exposes main, global, and owned queues.
`async` and `after_ns` retain their OCaml closure until the native callback
finishes and report uncaught callback exceptions to stderr. A stoppable
wait uses the runtime condition variable so the caller can sleep while
other queues continue. `ninja ocpkg_dispatch` verifies serial ordering and
a delayed stop using the default multi-thread ARC runtime.

Timer sources support leeway and one-shot or repeating delivery. Cancellation
runs on the target queue after its last event, then releases the retained ARC
callbacks. Cancelling a suspended source balances its native suspension so
cleanup can run. The smoke test covers one-shot cancellation and repeated
suspend and cancel calls.

A wall-clock timer accepts a Unix timestamp in nanoseconds and fires once.
It uses libdispatch wall time for calendar deadlines and acknowledges cancellation
on the source queue. The smoke fixture verifies delivery at the requested time.

Read and write sources accept an ARC Unix file descriptor and pass the byte
hint from libdispatch to the event handler. Ownership stays with the caller.
Close a descriptor after every source attached to it has acknowledged
cancellation. The pipe test sends a payload between read and write sources
and closes both descriptors in their cancellation handlers.

Vnode sources notify after registration and when a file changes. The registration
callback lets a reader catch up on writes made before the kernel watch was active.
The fixture writes after registration and closes the descriptor after cancellation.

Signal sources share an ignored POSIX disposition while they are active and
restore the previous disposition after the last cancellation, if the
disposition is still ignored. The smoke test receives both SIGUSR1 and
SIGWINCH and waits for their cancel handlers.

`Dispatch.main` hands the main thread to libdispatch after leaving the ARC
mutator gate. The smoke test submits work from a global queue to the main
queue and runs the cycle collector from the main-queue callback.

Weak references verify that completed async callbacks and cancelled timer
handlers release their captures. The same smoke binary passed with the
Dispatch C stubs and ARC runtime instrumented with ASan and UBSan on macOS
ARM64. LeakSanitizer was disabled in that run.

# SQLite row callbacks

The SQLite port supplies nullable and non-null row values and column headers
as separate OCaml arguments. `ninja ocpkg_sqlite3_callbacks` exercises
both callback forms against the system SQLite library.
It also covers failed and empty SQL preparation, preparation of remaining
SQL, and normal execution after a preparation error.

Column getters copy SQLite buffers and transfer one owned result to the
caller. The statement owns an unscanned wrapper with its SQL and retains
the database wrapper. Finalizing a cursor releases its SQLite resources.
The same handle still supports preparing the tail and recompiling until
the database closes. The regression reads rows repeatedly and checks the
live ARC block count after the statements and connections have closed.

The backup wrapper retains both database wrappers in scanned fields.
`finish` invalidates the native pointer and releases both callback users.
The regression also copies an in-memory database repeatedly and checks
the contents and block count. `ninja test_sqlite3_ownership` checks ARC
transfers in six getters and five backup operations against the C source.
It runs under `test_proofs` and requires a counterexample for each
deliberate extra retain.[^sqlite-ownership]

[^sqlite-ownership]: `tests/sqlite3_ownership.py` and the scope in `docs/library-proofs.md`.

# WebAuthn dependency overlay

The default catalog provides Mirage Crypto 2.4.1, including EC and the Unix
RNG port. `ninja ocpkg_mirage_ec` exercises entropy and P-256 signing.

`tools/stage-webauthn.py` adds WebAuthn 0.2.0 and its pinned dependencies to a
consumer's local snapshot. It uses the host toolchain to stage Yojson, Endian,
and WebAuthn's generated JSON codecs. The overlay uses the shared Zarith
adapter and system GMP. AutoAgent's native Hub fixture checks registration
challenge generation and rejection of an unknown token.

# Unicode character properties

Uucp 18.0.0 stages the modules in upstream’s `src/uucp.mllib` and
exports `Uucp`. `ninja ocpkg_uucp` vendors the pinned archive and runs
its public Unicode version, character category, and terminal width queries
under the ARC runtime.

Uuseg 18.0.0 depends on Uucp and Uutf and exports `Uuseg` and
`Uuseg_string`. `ninja ocpkg_uuseg` checks that combining marks, CJK text,
and a joined emoji split into the expected grapheme clusters under ARC.

# Native networking and parsing libraries

The default snapshot pins upstream Optint 0.3.0 and Encore 0.8.1 archives
and a Cstruct 6.3.0 port. Cstruct's Bigarray stubs use the ARC leaf headers
and package-owned symbols. The original license, opam metadata, and
applied FFI patch are included in the port's tree digest.

`ninja ocpkg_network_packages` checks immediate Int63 values, integer
wraparound, unaligned endian operations, overlapping packet blits,
Digestif's existing SHA-256 implementation on a Bigarray view, and Encore's
encoder and Angstrom decoder. Repeating the packet and codec operations
returns the live ARC object count to its warmed baseline after collection.

## Verification on macOS ARM64

On 2026-12-11, `ninja -j1 test_host test asan_test`,
`ninja -j1 ocpkg_merlin_editor`, and
`ninja -j1 bootstrap_ocpkg test_ppx_bootstrap` exited successfully.
The Linux-only freestanding test skipped on macOS.

The self-hosted Stage 2 package tool passed `merlin.sh --editor`,
`pkg_config.sh`, `import_opam.sh`, and `network_packages.sh` in sequence
with the Stage 2 stdlib. Merlin diagnostics and OCaml-LSP hover covered
the app, local wrapped library, and live PPX expansion in the editor
fixture. The host editor also checked the isolated Law Watch checkout at
`d2d6e36`, including the workspace server call and an SQLite dependency
type. Logs and command receipts are under `build/ocpkg-ecosystem/`.
[Compile-memory results](/concepts/compile-memory.md#package-ecosystem-regression-check)

# Console widgets and input

The Console 0.10.1 recipes pin a single upstream archive. The wrapped
`console` library exports `Console` and uses `console-text`,
`console-width`, Fmt, and Jsont. The separate `console-input` package
exports the pure `Console_input` line editor. These recipes cover rendering
and input state. The application owns terminal I/O and scheduling.[^console-release]

`ninja ocpkg_console` runs the standard native package commands against a
temporary workspace. It verifies styled and plain views, renders a panel
with a table and bar, tests grapheme-aware editing and history recall,
and checks that repeated rendering and editing return to the same
`arc_live_objects` count after collection.[^console-check]

# Verified vendoring

`Pkg_vendor` resolves dependencies before their users. `Pkg_project.read_lock`
validates the manifest's requirements and replacements against the closure
stored in the lock. Build, run, test, and offline vendoring use those recipes
across toolchain snapshot updates. Extraction first checks the entire
archive for unsafe paths, duplicate members, link and
device entries, and the 256 MiB limit. It then verifies the staged tree
digest before publishing it. Vendoring refuses a changed package directory
and offline mode uses existing digest-verified archives.

# Importing opam metadata

`tools/import-opam.py` reads normalized fields through opam and resolves
version constraints, alternatives, and conflicts against the selected
snapshot. Alternative branches retain their failure details when a formula
has no solution. Import variables control dependency and patch filters.
The source layout and native C flags come from explicit importer options.

For an unpatched HTTPS release archive the recipe records the URL, archive
SHA-256, archive root, and extracted tree digest. For a patched archive or
unpacked source, the local port's tree digest includes the original opam
file, applied patches, and their digests. The importer stages a
self-contained catalog, runs `ocpkg tidy`, and publishes the output
directory after the lock is written. [Opam formula and patch semantics](https://opam.ocaml.org/doc/Manual.html)

# Dependency commands

The native `ocpkg` binary initializes libcurl once per process. Downloads
accept HTTPS across redirects, allow 15 seconds to connect and 120 seconds
for the full transfer, and stream at most 64 MiB to the archive cache.
`add`, `tidy`, and `upgrade` read the selected catalog. `remove`, `verify`,
`query`, and `vendor` use the locked recipes. `add`, `upgrade`, and online
`vendor` can download a recipe's archive.

`add` accepts multiple `name[@version]` selectors and deduplicates requests
that resolve to the same pin. `remove` drops direct
requirements and unused vendor trees. `upgrade` refreshes selected direct
dependencies, or all direct dependencies when invoked without names.
`tidy` regenerates the lock for the current manifest, updates existing
vendor trees from offline sources, and leaves missing packages for
`vendor`. Dependency edits check existing trees before moving them, undo
vendor moves on publication failure, and share the project lock with
commands that read the lock or build against the vendor tree.
Catalog resolution, path packages, and workspace builds traverse dependency
edges in declaration order and emit each package after its dependencies.
Each resolver validates its own pins, paths, and rewriter constraints.
`clean` clears workspace build artifacts. `clean --global` clears shared
compiled artifacts (`pkg`, `stdlib`, `runtime`, `occ-unit`, `occ-obj`, `occ-c`),
downloaded archives, and the stat index. `version` prints the version declared
in `ocamlcc.opam`.

# Build cache

`Build_cache` hashes length-prefixed input fields and verifies the digest
of each stored artifact tree. Both `occ` and `ocpkg` share the same default
cache root (`Target.cache_dir`). The stat index under `$OCPKG_CACHE/stat-index`
reuses file digests while device, inode, size, and nanosecond modification
and change timestamps match. `--verify-cache` recomputes file hashes for
the build, and `ocpkg verify` recomputes vendor tree hashes. A builder writes
to a PID-scoped private staging directory (`Unix.getpid ()` prefix to prevent
PRNG filename collisions after `Unix.fork`), publishes successful outputs by
rename while the cache key is locked, and skips cleanup removal once renamed.

`ocpkg build` verifies the lock and vendor tree before preparing the
toolchain. Builds default to `Release` (`-O2`, full optimization, `debug_info = false`);
`--debug` / `-O0` selects `Debug` (`-O0 -g`, uninlined OCaml with `dbgloc`/bounds
checks preserved and source-built debug stdlib/runtime), `--release` / `-O2`
selects `Release`, and `-g` / `-g0` controls DWARF line info independently of
optimization level. The toolchain fingerprint covers the compiler, QBE, stdlib,
runtime, target, ARC profile, build mode, debug-info toggle, and compiler flags,
keeping Debug and Release cache entries isolated (`tests/ocpkg/debug_release.sh`).
Vendored recipes build into archives with `.a.opt` metadata in the shared package cache. A wrapped recipe
exposes its chosen public module and keeps its prefixed implementation
interfaces on the hidden OCaml load path. C recipes can stage headers next
to their sources, supply compiler arguments with `cflag`, and supply
downstream executable or shared-library linker arguments with `ldflag`.
C source and header names may contain hyphens, so recipes can preserve
upstream header names and their corresponding includes.

## Reuse across worktrees

Immutable root units (`OCPKG_CACHE/unit`), path-package builds, and verified
proof receipts (`OCPKG_CACHE/proof`) are shared across checkouts using
worktree-relative source identities (`short_path`, `-fdebug-prefix-map` for
C debug info) while keeping link receipts, binaries, and per-checkout
`unit-manifest.json` / `proof/manifest.txt` files local. Staging and
publication use CoW clones (`Sys_util.clone_file`: `clonefile`/`FICLONE` with
streaming fallback), `Build_cache` tracks `last-used` markers and OS-level
reader leases across builds, `ocpkg disk [--json]` reports read-only byte
counts, and `ocpkg prune` safely reclaims stale or over-budget entries.[^disk-plan]

[^disk-plan]: The disk plan distinguishes workspace growth, shared cache
    growth and temporary build files.

## Native C dependencies

Manifests and recipes accept `pkg_config NAME [OP VERSION]` and repeatable
`c_include DIRECTORY` directives. The lock preserves these recipe fields.
Include directories refer to workspace-relative or staged recipe paths.
Path-package header edits and changes in the flags returned by
`pkg-config` change the package cache key. A dependency's resolved linker
arguments are used by executable and shared-library links and are
included in the published package's `ldflags` file. With `--sysroot` on
Linux targets, `ocpkg` searches the SDK's multiarch `usr/lib`, `usr/lib`,
and `usr/share` pkg-config directories. It sets `PKG_CONFIG_SYSROOT_DIR` and
clears `PKG_CONFIG_PATH` for those subprocesses. A cross build without a
sysroot can provide a target `PKG_CONFIG` executable or `PKG_CONFIG_LIBDIR`.
`ninja ocpkg_pkg_config` builds and runs against a real C library.

## Cross-compiling Linux workspaces

`ocpkg build --target linux-amd64` and `--target linux-arm64` use the same
lock and vendor tree as `ocpkg build` on the host. Target packages, C stubs,
stdlib, ARC runtime, and link results use target-specific cache keys. For
non-host Linux amd64 and arm64 builds, the default executable lives at
`.ocpkg/bin/linux-<arch>/<name>`. A host build keeps `.ocpkg/bin/<name>`.
Use `-o` to select a specific output path.

Locked PPX dependencies build in a host toolchain. Their drivers execute on
the host and can be reused across all target builds. Target sysroot and
pkg-config settings apply to target dependencies and to the final program.
See the [Linux cross build commands](/concepts/build-pipeline.md#linux-cross-builds).

# Monorepo path packages

Manifests (`ocpkg.mod`) support local workspace packages and monorepo graphs via:

- `wrapped <Module>` / `wrapped false` and repeatable `export <Module>` for public wrapper interfaces
- `path <pkg> => <dir>` for recursive sibling `ocpkg.mod` dependencies (must resolve to distinct canonical `kind static` directories whose `module` name matches `<pkg>`, with acyclic path edges and no collision with snapshot `require` packages)
- `overlay <dir>` (generated/override files superseding matching basenames in `source`), `source_file <path>`, `exclude <rel_path>`, and `link_object <path>`
- relative `..` path references allowed on `entry`, `snapshot`, and `test <name> <entry> [<source>]`

`Pkg_vendor` unions `require` constraints across the root manifest and every reachable path package before locking into `ocpkg.lock`. Path package edges are recorded as `path <name> => <rel_dir>` in `ocpkg.lock` without hashing live source trees into the lock, and `Pkg_project.tidy` updates the lock without rewriting `ocpkg.mod`, allowing source edits inside path packages to rebuild directly with `ocpkg build` without re-running `tidy` or `vendor`.

`Workspace` hashes path-package inputs, source locations, transitive package
keys, and the toolchain. Each package's link scope follows transitive runtime
dependencies by package name and keeps the original order of the selected
archives. Sibling binaries and test suites that build the same
sources share archives in `$OCPKG_CACHE/pkg`. When an archive misses, OCaml
implementations, interfaces, and generated wrappers can reuse compiled units in
`$OCPKG_CACHE/path-unit`. The cache uses the original source filename with the
staged file's bytes, so a temporary directory's name does not invalidate a unit.
Typechecking uses the staged file to find its companion interface, including
when an overlay supplies one of the pair. Imported interfaces enter every
unit key, and compiled implementations also key on optimization metadata.
Generated wrapper references with absent CRCs
are skipped because they record aliases to units the typechecker did not load.
Native C and Objective-C objects are compiled on an archive miss.

`ocpkg build` also accepts `--test <name>`, `--ldflag <flag>`, and
`--depfile <path>` (Ninja GCC depfiles). It renames colliding executable
entrypoints to `Ocpkg_entry`.

# Parallel builds and progress

`Pkg_parallel` schedules independent dependency packages, module condensation-DAG
groups (`Dep_graph.plan_build_dag`), workspace C sources, generated C shims,
source-built stdlib/runtime objects, and XCFramework slices across `Unix.fork`
worker processes (falling back to sequential execution on Win32 or `-j 1`). A
non-blocking jobserver token pipe (`Pool.t`) caps total concurrent leaf builds
across nested package and unit scopes to `-j N`/`--jobs N` (or `OCPKG_JOBS`,
defaulting to `Domain.recommended_domain_count ()`). `Build_cache.peek` resolves
verified cache hits in-process without spawning workers, and workers return
`Digest_index` deltas over framed pipes so the parent merges and persists
stat-index updates once. Frames start with a 32-bit big-endian payload size.
Serial jobs and forked workers share dependency dispatch and completion. The
scheduler publishes a completed result before notifying the caller and making
its dependents ready through the same queue used by the module planner.

`Pkg_progress` writes build progress exclusively to `stderr` so `stdout`
remains clean for `build`, `run`, and `test`. On an interactive TTY (when
`TERM` is not `dumb` and `--verbose` is unset), it renders a single updating
status line with active units/packages and clears it before errors, `execv`,
or completion summaries; on non-TTY streams, `TERM=dumb`, or `--verbose`, it
emits newline-terminated milestones for compiled packages, units, and links
while staying quiet on cache hits. Pass `--no-progress` to suppress progress
output. `test/pkg_parallel_test.ml` and `tests/ocpkg/parallel_progress.sh`
cover DAG concurrency, `Digest_index` delta merging, cancellation, `-j`, and
`--no-progress`.

Recipes can opt into the ARC leaf C headers with
`cflag -DOCAMLCC_CAML_LEAF`. The headers expose borrowed tagged integers,
strings, writable byte buffers, and read-only record fields for C functions
that neither allocate ARC values nor call OCaml. The distribution archive
and source install carry the headers under `lib/occ/rt-src/caml`. The package
fingerprint includes those headers.

With `MIRAGE_CRYPTO_SOURCE` pointing at the unpacked Mirage Crypto 2.4.1
source, `ninja ocpkg_mirage_leaf` compares unchanged P-256 C stubs
against stock OCaml in both ARC profiles.

The Unix leaf adapter wraps a three-argument C call through
`arc_unix_call_leaf3`. It catches `uerror(operation, Nothing)` within
that C boundary and lets ARC propagate the corresponding
`Unix.Unix_error`. A wrapper can rename the upstream entropy function
at include time and expose the original entry point under the adapter.
`ocpkg_mirage_entropy` uses the same source directory to compare the
unchanged entropy stub's buffer slice and a forced `EIO` with stock OCaml.
The public API fixture in `tests/ocpkg/mirage_public.ml` checks a
known P-256 signature and the Unix RNG's offset write. It runs against
the installed stock Mirage packages as a reference for package integration.

Workspace units use the local `.ocpkg/cache/unit/` store, keyed by source
bytes, imported interface and export digests, and effective dependency
fingerprints. Workspace C sources compile on each build to pick up current
headers. The linker reuses a regular output whose inputs and digest still
match, with an execute permission check for executables. Executables and
shared libraries with custom linker flags resolve those inputs on every link.
The incremental test measures zero compiler and linker invocations
on an unchanged rebuild, then one compiled unit and relinking after a leaf
edit. `run` invokes the executable. `test` builds the selected manifest
entries, forwards arguments after `--`, and reports pass and failure counts.
Static and shared library builds cache their generated C bindings
alongside unit outputs. An explicit header path publishes the umbrella
header and every generated companion header. The CLI rejects conflicting
native and XCFramework output modes. An XCFramework pairs each ARM64 iOS
device or simulator archive with its own headers. Mach-O shared libraries
record the final output path as the install name for atomic publication.

On 2026-11-22, a warm, unchanged Cmdliner workspace in an extracted
macOS ARM64 bundle measured nine runs per command and toolchain. Median
`ocpkg build` time dropped from 707.3 ms to 13.7 ms, and median `ocpkg run`
time dropped from 706.0 ms to 15.4 ms. One warm build with `--verify-cache`
took 693.3 ms.

The 2026-11-23 review rechecked the unchanged Cmdliner workspace from a
relocated macOS ARM64 bundle. Over nine warm runs per command, the medians
were 15.3 ms for `ocpkg build` and 17.7 ms for `ocpkg run`. A reader blocked
while dependency metadata was being published and succeeded after the writer
released the project lock.

The native Crunch integration ran `ocpkg vendor` and `ocpkg build` on
macOS ARM64. All nine generation and runtime checks passed, including
byte-for-byte upstream golden outputs and both binary-data round trips.

# Allocating C primitives

`cflag -DOCAMLCC_CAML_ALLOC` selects the allocating C headers. A C wrapper
enters `ocamlcc_caml_call` at the OCaml entry point. The call owns every
temporary until return or raise, including a boxed value reduced to an
immediate and tuple fields initialized from borrowed arguments. The runtime
returns an owned result to OCaml. The call is synchronous, and field writes
are limited to initialization of fresh blocks.

Custom payloads store their bytes inline and use static operations with
no finalizer. Polymorphic comparison can call `compare_ext` for a mixed
immediate and boxed pair, and hashing calls the custom hash operation.
Named exceptions resolve through the existing `Callback` table. Each C lookup
returns a pointer to the registered value. The primitive's ARC frame keeps
the result alive through subsequent lookups in the same call.
Marshal supports the built-in custom kinds.

With `ZARITH_SOURCE` set to the unpacked Zarith 1.14 source directory and
GMP available through `pkg-config`, `ninja ocpkg_zarith` packages the
original OCaml and C sources with generated entry-point wrappers. It checks
GMP exponentiation, alias and tuple ownership, comparison, hashing, and
exceptions. A loop checks that temporary ARC object counts return to
baseline in both profiles.[^zarith-check]

From the snapshot directory, run
`python3 /path/to/ocamlcc/tools/stage-zarith.py /path/to/zarith-1.14 ports/zarith`.
The generic source, WebAuthn, and Zarith staging scripts share the tree
digest and snapshot recipe renderer in `tools/package_source.py`.
The helper writes the port and prints the recipe to add to the snapshot.
It preserves the upstream C and OCaml source bytes and takes the GMP flags
from the host's `pkg-config`.

[^zarith-check]: The fixture stages byte-identical sources and exercises the host GMP library.

# Domainslib task pools

The Domainslib port offers cooperative `Task` execution with
`num_domains:0` and opts into hosted CPU parallelism only with a positive
worker count. Hosted workers take unstarted callbacks from a mutex-protected
FIFO and run them on their own [Fiber scheduler](/concepts/wren-fibers.md).
Explicit `Fiber.fd_wait` releases the worker to run other tasks; blocking
Unix calls do not. A pending hosted `Task.await` uses a private notification
pipe to wake the awaiter without transferring a suspended stack between
domains. The zero-worker path needs no worker or task notification pipes.

`ninja ocpkg_domainslib` checks the packaged `Task` and `Chan` APIs across both
the multi-domain ARC runtime and `--single-thread-rc`: CPU work on two worker
domains, repeated awaits, cooperative `Fiber` I/O on both `num_domains:0` and
hosted workers, blocking Unix pipe rendezvous, nested await with exception
propagation, pool lifecycle/error contracts, `parallel_for`,
`parallel_for_reduce`, `parallel_scan`, and `parallel_find`. The Domainslib
port uses the Fiber+FIFO design instead of Saturn; separately,
`packages/ports/saturn/ws_deque.ml` stores `tab` in `Stdlib.Atomic.t` so
`caml_atomic_load_field` retains resized deque arrays under the slot's lock
before `caml_atomic_exchange_field` can release them, verified by
`ninja ocpkg_saturn_ws_deque`.

# Standalone bundle

`ninja dist` creates a host bundle with both binaries, QBE, both ARC
runtime archives and their sources, the canonical stdlib archive and
source bundle, the default snapshot, and its local recipe sources.
`lib/occ/toolchain.sha256` records hashes for the bundled executables and
resources. The macOS ARM64 and Ubuntu 24.04 ARM64 smoke tests verified that
manifest, moved the extracted prefix, and ran `ocpkg init`,
`ocpkg add cmdliner`, `ocpkg build`, and `ocpkg run` outside the checkout.
They also built the same low-level example with the bundled single-thread
runtime and from the canonical stdlib sources.

The tagged workflow for `tungd/ocamlcc` targets macOS ARM64, Linux x86-64,
and Linux ARM64. Its installer selects an archive for the host and checks
it against the release's `SHA256SUMS` before extracting it. A local macOS
fixture passed installation and rejected an invalid checksum. Release
publishing and the Linux x86-64 bundle remained unverified on 2026-11-22.
[Build and release jobs](/concepts/build-pipeline.md)

# Compatibility evidence

`tests/ocpkg/crunch_native.sh` records the nine native integrations and
the invalid-option exit check. The fixture verifies generated Lwt code
and interfaces as text. The upstream Lwt/Mirage consumer suite remains
outside that coverage. The checked-in evidence files preserve the source
and toolchain identities from their historical runs.

`ninja ocpkg_catalog` vendors and tests the public APIs of Astring,
Base64, Bytesrw, Fmt, Jsonm, Logs, Re, and Uutf. It passed on macOS ARM64
and Ubuntu 24.04 ARM64. The Fmt and Logs recipes cover their core libraries.
The review also passed `ocpkg_test` and `dist_smoke` on both hosts. On macOS,
the device and simulator XCFramework slices each contained a compilable
umbrella header and its companion headers.

Uucp 17.0.0's generated Unicode block table initially hit the ARM64
conditional branch range limit. With the QBE emitter fix, a custom snapshot
with the unchanged four upstream units builds on macOS ARM64 and prints
the same block count (`342`) as stock OCaml.
[ARM64 conditional branch reach](/concepts/vendored-qbe.md#arm64-conditional-branch-reach)

The local snapshot and recipes rely on repository review. The vendor
and cache checks verify selected source and artifact bytes. Native
builds use the host C tools, SDK, and system headers.

# Non-Lwt verification

`python3 tests/ocpkg/non_lwt.py` records per-command output and exit status in
`build/crunch/non-lwt/`. The native toolchain's macOS ARM64 run passed all
71 checks, including both Crunch plain golden tests, all 65 Cmdliner reference
comparisons, and the Ptime suites and API examples. The assertion-adapter
negative controls passed. See
`packages/evidence/non-lwt-macos-arm64.md` for every check and the explicit
upstream test-framework adaptation. No package or upstream test body was edited.

## Native port regression tests

The tree-sitter port and its JSON grammar are exercised together by
`ninja ocpkg_tree_sitter`. The smoke covers language metadata, parsing,
and query-based highlighting through both wrapped package interfaces.
The relocated toolchain smoke exercises the same check after vendoring from
the bundle's local ports.

The default snapshot includes the Mirage Crypto 2.4.1 core, EC, and RNG
packages. The Unix RNG ports Tterm's leaf-call adapter for OS entropy.
`ninja ocpkg_mirage_ec` covers the Unix RNG and P-256 key generation,
public-key serialization, signing and verification.

## Tree-sitter ARC handle regression

Native C and header compilation inputs may keep relative subdirectories. This
preserves grammar-specific include paths and allows multiple parsers with the
same basename in one package. OCaml compilation inputs remain flat.

`ninja ocpkg_tree_sitter` verifies language metadata, parsing, and query
highlighting through the wrapped Tree-sitter and JSON grammar packages.

## libcurl transport options

The Curl port selects transfer options from the SDK version when there is no
autoconf config header. `ninja ocpkg_curl` checks the timeouts,
connect-only and no-signal options, and exercises response body and curried
progress callbacks during a local transfer.
The smoke also reads the response code. The SDK selects response-code and
active-socket support for AutoAgent HTTP and CDP.
The ARC closure calls consume their argument references, including the boxed
progress counters. AutoAgent's combined Hub and research fixture exercises
those callbacks alongside allocations on the Dispatch request queue.

The Multi binding retains each attached easy handle and returns that same
handle on completion. Removal and cleanup release the retained reference.
The package smoke test checks handle identity and drains a file transfer.


# Native test tooling

The default catalog supplies flat CDP bindings with Jsonkit and
ppx_deriving, the Testcontainers PostgreSQL client on the ARC Lwt Unix
subset, and native Bisect instrumentation and reporting. See
`packages/README.md` for source pins, generation and API boundaries.
`tests/ocpkg/ci_ports.sh` exercises the consumer API and both normal and
SIGTERM coverage flushes.
