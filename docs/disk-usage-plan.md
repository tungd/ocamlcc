# Disk use across worktrees

**Proposed work.** Optimize for the extra disk space each active checkout
needs, the peak while agents build and the bytes left after worktrees go
away. A second checkout of the same revision should reuse unchanged work.
An edit in one checkout must leave every other checkout's binaries, source
locations and proofs intact.

## Where the bytes go today

| Scope | Existing behavior | Consequence |
| --- | --- | --- |
| Shared tool cache | [Workspace](../lib/workspace.ml) caches package archives and path-package units. [Pkg_toolchain](../lib/pkg_toolchain.ml) fingerprints tools, target, mode and debug settings. | Several projects can reuse dependencies. The shared store can grow across revisions and profiles. |
| Application worktree | Root units live in `.ocpkg/cache/unit`, link receipts in `.ocpkg/cache/link`, [proofs](../lib/proof_solver.ml) in `.ocpkg/cache/proof` and default executables in `.ocpkg/bin`. | Each worktree retains its own results. [Pkg_compile](../lib/pkg_compile.ml) also copies cached artifacts into temporary build directories. |
| Source paths | Unit keys include source paths. Path-package keys include on-disk paths. | Identical source bytes in another checkout can miss the cache. Some outputs legitimately depend on those paths. |
| Compiler development | [The Ninja generator](../tools/host-ninja.py) links individual host test executables under `build/host/test`. | Compiler worktrees can retain many binaries independently of the application cache. |

On 2026-12-15, the existing macOS checkout at `dd18c2e` had **1,114.0 MiB**
under `build/`, including **875.2 MiB in 68 host test executables**.
The machine's separate shared cache occupied **1,065.4 MiB**, including
529.4 MiB for packages, 220.0 MiB for stdlib and 161.3 MiB for PPX.
These are rounded allocated-block counts from `du -k` and file statistics
on an accumulated workspace. They establish neither the size of a fresh
application debug build nor how many bytes deletion would recover.

## Implementation order

1. **Report disk use.** Add a read-only `ocpkg` space report with text and
   JSON output. Separate workspace, shared cache, vendor sources, test
   executables, debug information, solver data and temporary files. Group by
   target and profile where recorded. Report logical bytes, allocated blocks,
   unique file identities and duplicate content estimates separately.
   Count hard links once. Mark shared extents unknown where the filesystem
   cannot report them. Include compiler Ninja outputs in the development
   measurement script, outside the application cache manager.
2. **Reduce duplicate storage.** Start with read-only cache inputs in the
   linker and compiler. Use private copy-on-write clones for files a build
   must modify, with a normal copy fallback. Keep user-editable outputs
   independent of cache inodes. Measure peak staging bytes and retained
   bytes separately. For the compiler suite, try a shared host test runner
   with per-test process isolation. Preserve individual Ninja targets,
   arguments, golden output and exit status. Compare relink time as well
   as binary size.
3. **Reuse work across checkouts.** Extend the existing
   [verified cache](../lib/build_cache.ml) to immutable root units and
   successful proofs. Use a small per-worktree manifest referencing
   content digests. Keep final outputs, mutable state and receipts local.
   Preserve the complete input key, including imported interfaces,
   toolchain, flags, target, PPX, native headers and contract evidence.
   Share a proof only under the same formula, solver, verifier and
   assumptions. Keep source locations in the requesting worktree.
4. **Make debug output relocatable.** Start with a worktree-relative
   source identity and a per-worktree source map. Test DWARF, backtraces,
   `__FILE__`, generated code, C includes and path-sensitive rewriters
   before sharing their outputs. Keep exact paths in keys wherever
   relocation changes behavior. Compare storing symbols once per build
   identity with embedding them in every test executable. Preserve
   source-level debugging, portable exports and distinct Debug, Release,
   `-g` and `-g0` semantics.
5. **Reclaim obsolete entries safely.** Keep per-key atomic publication
   and independent builds. Protect readers with leases from lookup through
   last use, including linking. Coordinate eviction with publishers on
   that key. Track worktree removal and crashed writers without assuming
   a missing checkout means no process is using its artifacts. Provide a
   dry run and opt-in age or size policies for unused generated data.
   Leave sources, vendored trees, downloaded archives needed offline,
   explicit exports and other worktrees' outputs alone. Report actual
   reclaimed space separately from estimates.

## Comparison scenarios

Extend the [incremental](../tests/ocpkg/workspace_incremental.sh) and
[debug](../tests/ocpkg/debug_release.sh) fixtures in disposable worktrees
with an isolated shared cache. Record the platform, filesystem, toolchain,
revision and cache state. Use the same sources and dependency lock.

- Measure cold and warm builds, tests and proofs in one checkout. Add a
  second worktree at the same revision, change one implementation there,
  then change a public interface. Record the incremental bytes across
  **both worktrees plus the shared store** at each step.
- Repeat for debug and release. Check each binary's output and source
  locations. Track cache hits, bytes written, peak temporary space,
  retained space and elapsed time. Separate Git checkout cost from build
  growth. Run heavy builds sequentially.
- Exercise concurrent use with lightweight cache clients and synthetic
  files. Interleave a reader, a writer publishing the same key, an
  unrelated writer and a prune attempt. Interrupt publication, corrupt a
  disposable entry and verify recovery without exposing partial data.
- Remove the disposable second checkout. Compare space immediately and
  after pruning unused generated data. Rebuild and debug the surviving
  checkout offline. Record any misses or stale paths.

## Implemented results

All five milestones above are implemented and verified on macOS ARM64:

1. **Disk-use reporting (`c1e677f`, `ocpkg disk [--json]`, `tools/disk-usage.py`)**:
   - Uses `ocpkg_lstat_disk` (no symlink traversal, hard-link deduplication by `(st_dev, st_ino)`), reports `logical_bytes`, `allocated_bytes` (`st_blocks * 512`), `unique_inodes`, and SHA-256 `duplicate_content_bytes`, and explicitly reports `shared_extents: unknown`.
2. **Consolidated host test runner & CoW staging (`fcb98e0`, `9184ff0`, `867edf6`)**:
   - `tools/gen-host-test-wrapper.py` and `tools/host-ninja.py` consolidate all host tests into one `build/host/test/runner.exe` dispatched via `OCAMLCC_HOST_TEST` in isolated processes with `# 1 "<src>"` source locations. Measured `build_host/test` dropped from **889.1 MiB logical / 889.7 MiB allocated** (294 files) to **17.7 MiB logical / 18.4 MiB allocated** (299 files, **97.9% reduction**; total `build/` **1.4 GiB -> 555.0 MiB allocated**).
   - `Sys_util.clone_file` (`clonefile` on macOS, `FICLONE` on Linux, streaming fallback) avoids extra object staging copies (`?stage_objects`) and clones staged inputs and published artifacts.
3. **Cross-worktree unit & proof sharing + relocatable debug paths (`fac8f5c`)**:
   - Root unit builds (`OCPKG_CACHE/unit`), path-package unit keys, and verified proof receipts (`OCPKG_CACHE/proof`) share across worktrees via worktree-relative `source_path` (`src/...`), `-fdebug-prefix-map` for C debug builds, `<ws>/.ocpkg/cache/unit-manifest.json`, and `<ws>/.ocpkg/cache/proof/manifest.txt`.
4. **Reader leases & safe eviction (`a1d39db`, `ocpkg prune`)**:
   - `Build_cache` writes `last-used` markers and holds advisory OS `Unix.lockf` reader leases across `Workspace.build` in `<store>/.leases/`. `ocpkg prune [--dry-run] [--max-age-days N] [--max-size-mb N] [--include-workspace] [--json]` reclaims corrupt entries, dead-PID `.stage-*` temps, aged entries, and LRU excess while skipping live leases and never touching source trees, `vendor/`, `archives/`, `stat-index/`, or `.ocpkg/bin/`.
   - Verified end-to-end across `test/pkg_disk_test.ml`, `test/sys_util_test.ml`, `test/proof_solver_test.ml`, `test/build_cache_test.ml`, `test/pkg_prune_test.ml`, and `tests/ocpkg/worktree_reuse.sh` (`ocpkg_worktree_reuse`).
