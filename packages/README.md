# ocpkg package catalog

`ocpkg` selects a curated dependency closure, vendors exact sources, and
builds projects offline. The catalog pins release archives by SHA-256 and
records the digest of each extracted source tree. The default cache lives in
`~/.cache/ocpkg`. Set `OCPKG_CACHE` to choose another cache.

Invoke `ocpkg build` and `ocpkg test` directly. The default job count comes
from `Domain.recommended_domain_count ()`. An explicit `--jobs N` takes
precedence over `OCPKG_JOBS`.

Use `ocpkg init` to create a project. `ocpkg add NAME[@VERSION] ...` pins and
vendors packages from the snapshot. `ocpkg remove NAME ...` drops direct
requirements and unused vendor trees. `ocpkg upgrade [NAME ...]` refreshes
the selected direct dependencies or all direct dependencies when given no
names. `ocpkg tidy` regenerates the lock from the manifest and the current
snapshot. It updates existing vendor trees from offline sources and leaves
missing packages for a subsequent `ocpkg vendor` command. `ocpkg query` lists
the locked closure.

Commit `ocpkg.mod` and `ocpkg.lock` alongside the project sources. The lock
contains the recipes used by `build`, `run`, `test`, and `vendor --offline`,
so installing a newer toolchain snapshot leaves the locked selection usable.
Offline vendoring restores missing packages from cached archives or the
local sources recorded by the lock. `ocpkg verify` recomputes vendor tree
hashes and rejects symlinks in vendored trees.

`ocpkg build` uses the local vendor tree. It keeps compiled dependency
archives, root units (`unit/`), verified proof receipts (`proof/`), and
export metadata in the shared cache, while keeping link receipts, binaries,
and unit manifests in `.ocpkg/`. Worktree-relative source identities allow
identical units and proofs to be shared across checkouts. Warm builds reuse
SHA-256 digests for files whose stat metadata matches.
`ocpkg build --verify-cache` rehashes the inputs and cached artifacts it
checks. `ocpkg disk [--json]` reports workspace and shared cache byte counts
and duplicate content without modifying files. `ocpkg prune [--dry-run]
[--max-age-days N] [--max-size-mb N] [--include-workspace] [--json]` safely
reclaims corrupt, stale, aged, or over-budget generated cache entries while
skipping active reader leases and preserving `archives/`, `vendor/`,
`stat-index/`, and `.ocpkg/bin/`. `ocpkg clean` clears local build
artifacts, `ocpkg clean --global` clears the shared cache stores, and
`ocpkg version` prints the tool version.

The [disk usage plan](../docs/disk-usage-plan.md) describes which artifacts
are shared today and proposes reuse across worktrees, relocatable debug
information and selective eviction of unused build artifacts.

## Check the workspace

`ocpkg check` typechecks the root sources in dependency order. It uses the
locked dependency and PPX drivers from a normal build. Dependencies may need
compiling on the first run. The root units write temporary interfaces only.
The command skips root code generation, assembly and linking.

`ocpkg check --json` writes one object with a `diagnostics` array on stdout.
Each compiler diagnostic carries its severity, code, message, source location
and related messages. Lines start at one and byte columns start at zero.
A missing pattern produces warning 8. Redundant cases and subpatterns produce
warnings 11 and 12. Warnings alone permit success. A syntax or type error
stops the check and returns a nonzero exit code.

Use [semantic queries](../docs/semantic-tooling.md) for typed holes, navigation
and caller impact. [Review a revision](../docs/semantic-review.md) with
`ocpkg diff HEAD`. For [interface contracts](../docs/contracts.md), use
`ocpkg test --contracts` to check calls or [`ocpkg prove`](../docs/verification.md)
to generate and solve obligations. The package command `ocpkg verify` checks
the workspace lock and vendor tree.

## Library contracts

First-party contracts live in [arc-unix/unix.mli](ports/arc-unix/unix.mli)
and [nghttp2/nghttp2.mli](ports/nghttp2/nghttp2.mli). The
[contract index](contracts/index) pins separate third-party packs for
[Eqaf](contracts/eqaf/0.10/eqaf.mlc), [Curl](contracts/curl/0.10.0/curl.mlc),
[Curl.Multi](contracts/curl/0.10.0/curl.Multi.mlc) and
[SQLite3](contracts/sqlite3/5.4.2/sqlite3.mlc) to their source recipes.
`ocpkg tidy` records matching packs in the lock. `ocpkg vendor` places
them in `vendor/.contracts/`. `ocpkg verify` checks their digests. During
typed inspection the declarations must match the compiled package
interface, including nested modules. Native assumptions appear in
[verification reports](../docs/verification.md#read-the-report).
Run `python3 tools/contract-coverage.py` from the repository root to
count annotated declarations. Proof status is reported separately.

## Editor setup

Run `ocpkg merlin` after vendoring, and rerun it when the manifest, lock,
or module interfaces change. It prepares interfaces for the workspace and
its libraries, then writes `.merlin` files at the project roots and source
directories. It uses the same host PPX executable and arguments as a
normal build. Existing hand-written `.merlin` files are preserved.

Use Merlin and OCaml-LSP built for the OCaml version used by `occ` (5.5
for the current toolchain). With `dot-merlin-reader` installed, start
OCaml-LSP with `ocamllsp --fallback-read-dot-merlin`.
`ninja ocpkg_merlin_editor` checks both editor clients.

## Native builds

`ocpkg run -- args` runs the application. `ocpkg test [NAME ...] -- args`
forwards arguments to the selected tests and prints the result count. Use
`ocpkg build --static --emit-header PATH` for C bindings, or
`ocpkg build --xcframework` on macOS with the Xcode iOS SDKs to package
device and simulator libraries. Recipes can list staged C sources and
headers, repeat `cflag` for compiler arguments, and repeat `ldflag` for
executable and shared-library linker arguments. Each directive contains a
single argument. Workspace C sources compile on each build so the C compiler
can read their current headers. Executable and shared-library builds with
custom linker flags relink so the linker can resolve their current inputs.

Use `pkg_config NAME` or `pkg_config NAME >= VERSION` to resolve C compiler
and linker flags for a system library. Use `c_include DIRECTORY` for
headers in your port. In `ocpkg.mod` the path is relative to the manifest.
In a snapshot recipe it refers to staged `file` destinations. These
directives apply to root workspaces, path packages, and locked recipes.
On macOS, `ocpkg build --target linux-amd64` and `--target linux-arm64`
can use Zig to compile the locked workspace locally. The executable goes
under `.ocpkg/bin/linux-<arch>/`. Use `--sysroot DIR` with a Linux SDK and
Clang with LLD or GNU cross tools when linking target system libraries.
Without a sysroot, set `PKG_CONFIG` or `PKG_CONFIG_LIBDIR` to select a
target's package configuration explicitly. PPX drivers run on the host.
[Package formats and build inputs](../.okf/concepts/package-catalog.md)

## Import an opam package

With Python 3.12+, Git, opam 2.4+, and a built `ocpkg`, run:

```sh
python3 tools/import-opam.py path/to/pkg.opam \
  --output imported --archive upstream.tar.gz --source-dir lib
```

The importer selects a closure against the default catalog or `--catalog`.
It checks opam version formulas, reports conflicts with selected pins, and
applies enabled patches from `--patch-dir`, the sibling `files/` directory,
or the source. An unpatched HTTPS archive becomes an archive recipe.
Patched or unpacked sources become a local port with the opam file and
patch receipts included in its tree digest. The output contains
`import.snap`, `ocpkg.mod`, and a lock generated by `ocpkg tidy`.

Use `--source` for an unpacked tree, `--module STAGED<=SOURCE` for explicit
inputs, and `--var NAME=VALUE` to set the import's filter context.
The importer uses the selected source layout and compiler flags in place of
upstream build scripts. Specify native C dependencies with `--pkg-config`
and `--c-include`. Imports requiring opam substitutions, pin overrides, or
conflict classes need a curated recipe. Run `ninja ocpkg_import_opam` to
verify import, vendoring, and a native run against patched sources.

## Daily-use packages

The default snapshot also includes Astring, Base64, Bytesrw, Fmt, Jsonm,
Logs, Re, and Uutf. `ninja ocpkg_catalog` vendors these packages into a
clean workspace, builds an executable using their public APIs, and runs its
manifest test. Fmt and Logs include their core libraries.

Optint 0.3.0, Cstruct 6.3.0, Digestif 1.3.1, and Encore 0.8.1 are
available in the default snapshot. `ninja ocpkg_network_packages`
checks immediate integers, binary packet access, a SHA-256 digest over
a Cstruct view, and an Encore encoding and parsing round trip under ARC.

## Crunch 4.1.0

The default snapshot selects Crunch 4.1.0, Cmdliner 1.3.0, and Ptime 1.2.0,
plus a local ARC Unix adapter for the API Crunch uses. It retains the
previously verified release checksums and source-tree digests. The Crunch
recipe compiles the upstream sources and stages `realpath.unix.ml` as
`realpath.ml`.

Build the checkout tools and run the native integration:

```sh
ninja
sh tests/ocpkg/crunch_native.sh build/bin/ocpkg build/crunch
```

The integration uses `ocpkg vendor` and `ocpkg build` and records command
logs and nine check results in `build/crunch/receipt.txt`. The checks cover
version and help, four upstream byte-for-byte matches, two binary-data
round trips, and live-clock output. The invalid option probe also checks
the expected exit status.

## Upstream non-Lwt tests

After the native integration, run the separate differential harness:

```sh
python3 tests/ocpkg/non_lwt.py
```

The native toolchain's macOS ARM64 run passed all 71 checks. It compared
65 invocations of 18 upstream Cmdliner programs with stock OCaml, ran Crunch's
two plain golden checks, and ran the upstream Ptime assertions with a test-only
B0 adapter and independent libc calendar oracle. The harness preserves the randomized loop counts and
checks nine deliberate assertion failures on both compilers. The coverage
excludes the Lwt/Mirage consumer, Ptime's upstream-disabled exhaustive test,
and its optional clock target.
[Recorded non-Lwt results](evidence/non-lwt-macos-arm64.md)

The Unix adapter supports directory enumeration, chdir, realpath, file size,
gettimeofday and gmtime. Directory handles snapshot names, errors raise
`Sys_error`, and calendar conversion uses Ptime's supported range.

## Catalog trust

The checked-in snapshot and recipes rely on repository review. The digests
verify selected source bytes, file paths, and executable bits. Vendoring
preserves upstream archive contents and licenses, and refuses changed
package directories. Native recipe code builds with the invoking user's
access and the host SDK and system headers.

## Instrumented test tools

`ppx bisect_ppx` plus `require bisect-runtime 2.8.3` instruments a consumer.
Build the reporter in a separate executable project named `bisect-report`
with only `require bisect-report 2.8.3`. Run
`sh tests/ocpkg/ci_ports.sh build/bin/ocpkg` from the repository root for
the native signal, coverage, CDP, schema and Testcontainers API examples.

The catalog pins the CDP 0.1.0, Jsonkit 1.0.0, Testcontainers 0.1.0 and Lwt
6.1.2 release archives. The CDP package is flat as upstream intended. It
exposes both `Cdp_page` and `Cdp.Page`. Consumers should give their own
browser helpers a name distinct from the upstream `Cdp_browser`.

The Lwt recipe selects the upstream core promise, sequence and list modules
with runtime events disabled. `arc-lwt-unix` implements the POSIX subset in
its interfaces using ARC fibers. It covers the Docker socket, channels,
subprocesses, timers and signal hooks used by the Testcontainers runner.
It does not provide all of lwt.unix. Upstream Testcontainers expects
`/var/run/docker.sock`, publishes exposed ports on all interfaces by
default and starts a container before its standard cleanup bracket.
Callers needing loopback isolation and cleanup on readiness failure should
configure the Docker request and bracket the created ID before startup.

Local sources and generated inputs follow the upstream build rules.

- Yojson 3.0.0 comes from the installed library after ocamllex and mucppo.
- ppx_deriving 6.2.0 supplies show, eq and make. Expand both API files
  with `cppo -n -V OCAML:5.5.0`. The runtime comes from the release archive.
- Bisect uses upstream commit `7061d643ff492b0045796357ee6917ded21fb1f0`
  for ppxlib 0.38 compatibility. The 2.8.3 catalog label identifies this
  snapshot. Generate the exclusion parser with ocamlyacc, the lexer with
  ocamllex and the reporter assets from the three files listed in
  `src/report/dune`. The reporter runs as an executable directly.
