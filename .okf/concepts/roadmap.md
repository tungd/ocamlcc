---
type: Concept
title: Roadmap
description: Priorities for safety, token efficiency, predictable memory and disk use, with verification coverage and diagnostics.
tags: [roadmap, tooling, formal-verification, runtime]
status: stable
generated:
  by: antigravity/1
  at: 2027-01-03T01:40:00Z
sources:
  - id: disk-plan
    resource: ../../docs/disk-usage-plan.md
    title: Worktree disk use and shared artifact lifetime
  - id: verification-plan
    resource: ../../docs/verification-plan.md
    title: Capability checks, library contracts and resource accounting
  - id: semantic-tooling
    resource: ../../docs/semantic-tooling.md
    title: Typed navigation
  - id: semantic-review
    resource: ../../docs/semantic-review.md
    title: Git revision review
  - id: contracts
    resource: ../../docs/contracts.md
    title: Interface contracts
  - id: verification
    resource: ../../docs/verification.md
    title: Typed verification
  - id: proof-solver
    resource: ../../docs/proof-solver.md
    title: SMT and Lean replay
  - id: proof-diagnostics
    resource: ../../lib/proof_diagnostics.ml
    title: Compiler verification policy and diagnostics
  - id: verified-compilation
    resource: ../../docs/verified-compilation.md
    title: Bounds certificates and preservation
  - id: sccp-validation
    resource: ../../docs/sccp-validation.md
    title: integer folds
  - id: ownership-proofs
    resource: ../../docs/ownership-proofs.md
    title: ARC rules
  - id: library-proofs
    resource: ../../docs/library-proofs.md
    title: Standard library, runtimes and Unix ports
  - id: design-doc
    resource: ../../docs/design.md
    title: OCamlCC design and verification architecture
  - id: bounds-test
    resource: ../../test/bounds_test.ml
    title: Native and embedded bounds-check regression cases
  - id: pipeline
    resource: ../../lib/pipeline.ml
    title: Target integer widths in the shared frontend
  - id: nrf52840-spec
    resource: https://docs.nordicsemi.com/r/bundle/ps_nrf52840/page/keyfeatures_html5.html
    title: Nordic nRF52840 product specification
  - id: rp2040-spec
    resource: https://www.raspberrypi.com/products/rp2040/specifications/
    title: Raspberry Pi RP2040 specifications
  - id: cortex-m-probe
    resource: ../../tests/embedded_prototype/README.md
    title: Cortex-M library prototype and reproduction commands
---

# Development priorities

OCamlCC should make an ordinary OCaml change safe to review and cheap to
understand. Prioritize safety, predictable memory overhead, token
efficiency and modest disk use across worktrees over peak throughput.
Keep execution fast enough for the application and let developers adopt
contracts one module at a time.

## Current coverage

The plan in `docs/verification-plan.md` connects these
goals to specific changes and regression cases.[^verification-plan]

- **Safety.** Implemented `needs { ... }` capability bounds and static
  typed-tree capability inference (`Capability_analysis`: `clock`, `filesystem`,
  `network`, higher-order callback propagation), cross-package assumption
  propagation (`Library_contracts`), named region writes and aliasing
  (`writes`, `Array.disjoint`, `old (Array.get ...)` in `Proof_ir`/`Proof_lower`),
  and static descriptor/resource ownership transfer (`opens`/`borrows`/`closes`
  in `Resource_analysis`).
- **Adoption.** Inline contracts live in first-party `.mli` files (including
  `arc-unix/unix.mli` [57 clauses] and `nghttp2/nghttp2.mli` [15/15]). Sparse
  third-party `.mlc` packs for Eqaf (1), Curl (91, `r2`) and SQLite3 (59, `r3`;
  `db_close` kept unannotated) ship via `packages/contracts/index` and
  `vendor/.contracts/<pkg>/`, validated against `.cmi` signatures without
  entering compiler search paths, with catalog coverage reported by
  `tools/contract-coverage.py` (223 clauses total: `inline=72`, `sidecar=151`).
  `webs-http2` and `webs-http3` are classified as `first-party`.
- **Token efficiency.** Implemented shared compact summaries (`--compact` and
  JSON `"summary"`, `Semantic_summary`) across `context`, `impact`, `diff`, and
  `prove`, plus per-definition summary caching (`Summary_cache`, line-independent
  `definition_fingerprint`) reporting `summary_stats` (`reused`, `computed`).
- **Memory predictability.** Exposed `arc_live_bytes`, `arc_cycle_roots`,
  `arc_local_magazine_slots`, and process RSS telemetry in `runtime/arc.h`/
  `runtime/primitives.c`, with application memory-lifetime workloads
  (`retained_slice`, `copied_slice`, `parse_discard`, `foreign_buffer`) in
  `tools/memory-profile.py` separate from compiler memory (`tools/compile-memory.py`).
- **Disk use.** Implemented workspace and shared-cache accounting
  (`ocpkg disk [--json]`, `tools/disk-usage.py`), the shared isolated host
  test runner (`build/host/test/runner.exe`), CoW staging clones
  (`Sys_util.clone_file`), cross-worktree unit/proof reuse with relocatable
  source paths and per-worktree `unit-manifest.json`, and reader-leased safe
  pruning (`ocpkg prune`). Verified in `ocpkg_worktree_reuse`,
  `pkg_disk_test`, `pkg_prune_test`, and `build_cache_test`.[^disk-plan]

## Existing work areas

The numbers below identify the original work areas. The next changes span
several of them, sharing symbol identities, locations and evidence across
tools.[^design-doc] Application platform work (4) remains deferred.

| Priority | Work | What a developer should be able to do |
| --- | --- | --- |
| 1 | Compiler feedback | Check a workspace without linking, see missing match cases, get source-level backtraces, and consume structured diagnostics in tools. |
| 2 | Semantic tooling | Query public signatures, definitions, references and documentation. At a typed hole, see the expected type, available values and candidate expressions. |
| 3 | Semantic review | Compare public APIs across revisions, find affected callers and tests, and see which functions may now raise or suspend. Distinguish inferred behavior from unknowns. |
| 4 | Application platform | Format, build, run and test a project in a short edit loop. Use structured concurrency, HTTP and database libraries with the same toolchain. |
| 5 | Formal specifications | Add optional contracts to module interfaces, run executable assertions, and review changes to contracts separately from implementation changes. |
| 6 | Automated verification | Generate proof obligations from typed code, check target-specific arithmetic and bounds with SMT solvers, and inspect counterexamples at the source. |
| 7 | Proof engineering | Supply invariants and lemmas, reuse unaffected proofs across edits, and take unresolved obligations into an interactive prover. |
| 8 | Verified compilation | Check individual compiler transformations, then formalize the language fragment, ARC ownership rules and runtime behavior those checks rely on. |

Model integrations, schema derivation and validation, and application-specific
effect abstractions belong in libraries. The compiler supplies general tools
that work independently of the editor, coding agent or model.

## Implementation plan and evidence

The table records current functionality across capabilities, contracts, proofs,
compact review, storage reuse, and resource accounting.

| Priority | Implementation | Reproduce with `ninja` |
| --- | --- | --- |
| 1 | Structured diagnostics, missing match cases and [native exception backtraces](exception-backtraces.md) including replay and fiber boundaries. | `ocpkg_check test_exception_backtrace` |
| 2 | Typed navigation[^semantic-tooling], constructor and field references, compact summaries (`--compact`), expression holes and suggestions. | `ocpkg_queries test_host_semantic_index_test` |
| 3 | Git revision review[^semantic-review] compares signatures, contracts, exception, suspension and capability changes, proof outcomes at both integer widths, callers and tests. | `ocpkg_review ocpkg_proof_review test_host_semantic_review_test` |
| 5 | Interface contracts[^contracts] (inline `.mli`, third-party `.mlc` packs, catalog coverage, `needs`, `writes`, `opens`/`borrows`/`closes`) feed runtime checks, semantic review and proof generation. | `ocpkg_contracts ocpkg_library_contracts ocpkg_http2_contracts ocpkg_handle_contracts ocpkg_contract_coverage test_host_contracts_test test_host_library_contracts_test` |
| 6 | Typed verification[^verification] checks capabilities, descriptor lifetimes (`Resource_analysis`), summary caching, and target-specific scalar/region/alias checks (`Proof_lower`, Z3), plus ARC application memory profiling. | `ocpkg_verification ocpkg_capabilities ocpkg_summary_cache ocpkg_resources ocpkg_memory_profile test_host_proof_region_test test_host_resource_analysis_test ocpkg_prove` |
| 7 | Verified helper calls, local assertions, induction for tail-recursive loops, proof reuse and SMT and Lean replay[^proof-solver]. | `ocpkg_composition ocpkg_call_sites ocpkg_imported_values ocpkg_sidecar_values test_host_proof_solver_test ocpkg_proof_lean` |
| 8 | Bounds certificates and preservation[^verified-compilation], integer folds[^sccp-validation] and ARC rules[^ownership-proofs]. | `test_proofs test_lean` |
| 9 | Worktree disk accounting, shared isolated host test runner, CoW cloning, relocatable unit/proof reuse, and safe `ocpkg prune`[^disk-plan]. | `ocpkg_worktree_reuse test_host_pkg_disk_test test_host_pkg_prune_test` |

### Automatic diagnostics

`ocpkg check`, root builds, runs and tests, and direct `occ` compilation
warn on unproved declared contracts. Use `--verification error` to make
findings fatal, including conditional assumptions. `--verification off`
skips automatic checks. `--contracts` separately instruments calls at
module boundaries. Direct calls can have precondition checks even in
an unannotated function.[^proof-diagnostics]

Selecting a caller with `ocpkg prove` still checks the helpers it uses.
A changed implementation can block an otherwise cached caller. A native
assumption travels with the result.[^verification] `ocpkg diff HEAD`
compares value proofs at 31 and 63 bits and static capability and resource
verdicts once. The report includes a changed finding, source location,
available witness, affected callers and tests.[^semantic-review]

Run `ninja ocpkg_verification` for command behavior on cold and cached
builds. Linux CI runs `test_proofs` with Z3. Capability and descriptor
checks work without a solver. SMT obligations report `unknown` when Z3
is unavailable. `ocpkg env` reports the solver selected by `OCC_Z3` or
discovered on `PATH` or beside the tool. `OCC_LEAN` selects the replay tool.
The solver cache distinguishes satisfiable preconditions from proved
properties. A hit for one cannot answer the other. Failed, inconsistent
and unknown results are recomputed.[^proof-solver]

## From a code change to a proof

Consider this guard from the embedded bounds regression, written with ordinary
array syntax.[^bounds-test]

```ocaml
let edge a i =
  if i >= 0 && i <= 1073741823 && i + 1 < Array.length a
  then a.(i + 1)
  else 0
```

The property is that the index is in bounds whenever the guard succeeds.
With 63-bit signed integers, the upper limit on `i` prevents overflow.
With 31-bit signed integers, `i = 1073741823` and a one-element array make
`i + 1` wrap to `-1073741824`. The last comparison succeeds and the index
is negative.[^pipeline]

The [bounds optimization](compiler-pipeline.md#bounds-checks) retains
the embedded check. To see the same issue at the source, put the function
in `src/math.ml` and add this contract to `src/math.mli`.

```ocaml
val edge : int array -> int -> int
(*@ r = edge a i ensures i < 0 -> r = 0 *)
```

`ocpkg prove Math.edge` checks every reachable read in addition to the
postcondition. `ocpkg prove Math.edge --target embedded` reports the
out-of-bounds input. Replacing the last comparison with
`i < Array.length a - 1` makes the access safe on both targets.

The contract also matters. A change that replaces the guard with `false`
would satisfy index safety while returning zero for every input. A caller
that depends on reading the next element needs a postcondition specifying
the result. Review should surface changes to those guarantees and to the
assumptions a proof uses.

## What a proof covers

- **Application code.** A proof covers the stated properties under its
  preconditions and the verifier's target model. It trusts the compiler,
  runtime, symbolic translation, solver and local proof cache.
- **Compiler transformations.** The compiler checks numerical certificates
  for removed bounds checks. Lean proves preservation in a pure model
  with arithmetic, branches, bindings, division and checked reads.
- **Libraries and runtimes.** `ninja -j1 test_library_proofs` runs Z3 on
  typed [standard library](stdlib-compatibility.md) and [package tool](package-catalog.md#package-proofs)
  arithmetic and selected C expressions in ARC, the embedded runtime,
  `arc-unix` and the HTTP ports. `test_owned_proofs` also checks the pinned
  LSQUIC packet number and varint helpers.
  Loop invariants and ownership transitions use separate handwritten
  models. The checks assume valid input states and syscall conventions.
  They leave concurrency and native code generation outside the proof.[^library-proofs]

# Original compiler milestones

Older documents use phase numbers for the initial implementation. The table
records those milestones separately from the development priorities above.

| Original phase | Current implementation |
| --- | --- |
| 1. Lambda to QBE | [Frontend, ANF, closures and native code generation](compiler-pipeline.md) |
| 2. ARC and allocator | [Perceus reuse, weak references and cycle collection](perceus-arc.md) |
| 3. Fibers and I/O | [Stackful coroutines, cooperative scheduling and descriptor waits](wren-fibers.md) |
| 4. Mobile and cross builds | [Embedded QBE, C bindings, Linux cross builds](build-pipeline.md) and iOS XCFrameworks. Full mobile packaging remains open. |
| 5. Core standard library | [Pinned upstream sources, ARC overlays and compatibility tests](stdlib-compatibility.md) |

# Compiler and runtime work

1. Eligible wide native tail calls on ARM64 and AMD64 SysV or Apple now
   reuse their incoming stack slots. [Tail calls](tail-calls.md)
2. Linux and macOS use the normal OS-backed runtime by default. The Linux
   archive probe exercises host-provided startup and platform services for
   the planned embedded profile. [Runtime profiles](platform-abstraction-layer.md#runtime-profiles)
3. ARC now reserves its cycle trial table from the number of buffered roots
   and bounds hosted cycle trials and automatic finalizer drains via
   `collect_cycles_slice`, `ocamlcc_arc_collect_slice`,
   `ocamlcc_arc_sched_slice` (in `Fiber` `sched_poll`), and 16-callback /
   250 µs automatic finalizer caps (`9a5edbe`). On isolated 32,768-root
   cycles, `Gc.major_slice 0` max pause dropped from 3,790 µs to 18 µs
   (210×); on `tests/arc_pause_latency.ml`, `SLICE_PAUSE_US` p99 dropped
   from 427–444 µs to 49–53 µs (8.4×) and `FIBER_PAUSE_US` p95/p99 from
   4,142–4,263 µs to 1,794–1,913 µs with zero leaks under ASan/UBSan and TSan.
   [Trial table sizing](perceus-arc.md#trial-table-sizing),
   [Bounded slices](perceus-arc.md#bounded-incremental-cycle-slices-and-finalizer-draining).
4. QBE is now embedded in-process inside `occ` (`libqbe.a` + `Qbe_embed`),
   so a standalone `occ` binary compiles `.ml` directly to target assembly
   without an external `qbe` subprocess (`--qbe <path>` remains an override).
   A cross-build still needs a target assembler, linker, and the target
   runtime and system libraries.
   [Build pipeline](build-pipeline.md)

Keep automatic ARC and QBE, with Bigarray as the opt-in path for contiguous
data and reusable native buffers on ARM64 and AMD64 Linux and macOS. The
[memory-view implementation brief](memory-views.md) records the
ownership contracts, compiler work, FFI changes, and behavioral checks.

# Embedded targets

The primary firmware targets are the Nordic nRF52840 (Cortex-M4 with
FPU)[^nrf52840-spec] and Raspberry Pi RP2040 (Cortex-M0+).[^rp2040-spec]
The embedded backend emits C for the board SDK to compile for 32-bit
Arm. It uses 31-bit tagged integers and an arena allocator. The QBE path
targets 64-bit architectures.

The 64-bit Linux archive exercises the [embedded library interface](platform-abstraction-layer.md#runtime-profiles)
with host-owned startup and platform services. The shared runtime keeps
its existing ARC ownership model.

## Cortex-M prototype

The first prototype reused the OCaml frontend, ANF lowering, and ARC pass. A
fixture-specific C emitter lowered the resulting retain and release operations
into a single-threaded runtime for acyclic pairs. The firmware linked the
runtime and the emitted function as a static archive and owned startup and UART
output.[^cortex-m-probe]

The same generated C ran in Wokwi's local RP2040 emulator with Pico SDK 2.3.1
and in Renode for the nRF52840 with Zephyr 4.2.0. Each simulator reported 514
correct calls, including 31-bit integer wraparound, 514 allocations and retains,
one peak live pair, and zero live pairs after each call.
The generated C and arena also passed the same checks on macOS with
AddressSanitizer and UndefinedBehaviorSanitizer enabled.

| Target | Firmware flash image | Archive code (`.text*`) | Arena |
| --- | ---: | ---: | ---: |
| RP2040 | 14,768 B | 330 B | 96 B |
| nRF52840 | 19,968 B | 346 B | 96 B |

The archive uses 112 B of static RAM on both targets, including the arena and
four counters. These are build sizes and emulator results for the pair fixture.
The port still needs general block layouts and the rest of the runtime.

## Stateful embedded library

`occ compile-embedded` emits C and an optional header through the shared
[compiler pipeline](compiler-pipeline.md#embedded-c-emission).
The toolchain distribution includes the embedded runtime sources. SDK builds
create the firmware and archive. The sensor fixture's C API creates an opaque
handle, replaces its owned OCaml state on each sample, and releases it at
teardown. The state stores the two hysteresis thresholds and current output.

RP2040 and nRF52840 passed the same 448-sample replay with two independent
handles. Peak occupancy was three slots or 60 B. The capacity probe kept six
handles live, rejected another creation, and stepped an existing handle. It
peaked at seven slots or 140 B. Both runs returned to zero live objects.

| Target | Firmware flash image | Archive code (`.text*`) | Archive static RAM | Arena reserved |
| --- | ---: | ---: | ---: | ---: |
| RP2040 | 16,032 B | 784 B | 176 B | 160 B |
| nRF52840 | 21,188 B | 806 B | 176 B | 160 B |

Sizes cover the arithmetic and sensor fixtures together. The runtime is
single-threaded and supports acyclic blocks with up to three fields. The SDKs
continue to own startup and I/O.

The installed toolchain built and ran the host fixture using its packaged
embedded runtime sources. The host fixture also passed AddressSanitizer and
UndefinedBehaviorSanitizer checks. The self-hosted Stage 2 compiler passed
the same fixture. [Bootstrap verification](self-hosting.md#embedded-c-verification)

# Key risks

| Risk | Mitigation |
|------|------------|
| Stack growth across wide tail calls | Self and intra-SCC backedges use phis at any arity. ARM64 and AMD64 SysV or Apple tail calls can reuse incoming stack slots. Calls requiring a larger area still use the ordinary ABI. [Tail calls](tail-calls.md) |
| Hidden reference cycles leak under pure ARC | `Weak.t` in stdlib; warnings on cyclic `let rec`; opt-in trial-deletion collector. |
| Shadow-stack overhead on deep call chains | Static yield-effect inference — only potentially-suspending functions spill to the shadow stack. |

# Port branch reconciliation

Audit against PR #1 (`fix/ci-regressions` `0d9533a`, rebased and merged onto `main` at `02c05c7`, local and GitHub Actions CI green):

| Branch / worktree | Rebase status | Assessment & remaining work |
| --- | --- | --- |
| `ports/nghttp2-atlas` (`eb0330c`) | Conflicts in 6 files (`build.ninja`, `packages/ports/nghttp2/{nghttp2.ml,nghttp2_stubs.c}`, `packages/snapshots/default.snap`, `test/ocpkg_format_test.ml`, `tests/ocpkg/nghttp2_smoke.ml`) | **Superseded.** All commits (`f76ae63`, `e9b0a57`, `eb0330c`) are already landed and hardened on `main` (with `h2_bounds.h`, `CamlinternalSlice.valid`, and Z3 transport proofs). Safe to retire. |
| `ports/webs-http2-atlas` (`c62ce36`) | Conflicts in 8 files (above 6 + `packages/ports/webs-http2/webs_http2.ml`, `tests/ocpkg/webs-http2_smoke.ml`) | **Superseded.** Both commits (`145f139`, `c62ce36`) are already landed and hardened on `main` (`CamlinternalSlice.valid`, negative `max_body_bytes` guard, two-chunk `Drained` smoke). Safe to retire. |
| `ports/atlas-ci` (`a357592`) | Conflicts in 18 files (`.okf/*`, `build.ninja`, `host.ninja`, `lib/{ccalls,codegen_expr}.ml`, `packages/ports/{arc-lwt-unix,nghttp2}/*`, `packages/snapshots/default.snap`, `runtime/{arc.c,arc_internal.h,signals.inc}`, `test/{arc_inline,ocpkg_format}_test.ml`, `tests/ocpkg/nghttp2_smoke.ml`) | **Superseded.** `fe35d19` (`Sys.signal`, `bisect_ppx`, `cdp`, `testcontainers`, `yojson`, `ppx_deriving`, `arc-lwt-unix`) and `a357592` (compact ARC drops on exception paths) are already landed and superseded on `main` (`ocamlcc_poll_pending`, unified inline-atomic ARC). Wait until `school-atlas` bumps `build/arc/ocamlcc.rev` off `a357592` before deleting `origin/ports/atlas-ci`. |
| `../../std23/school-atlas-nghttp2` (`refactor/webs-http2`, `3710c47`) | Rebased onto `school-atlas` `main` (`4b3666b`); 2 commits ahead (`ce48dd4`, `3710c47`) | **Unified & verified locally.** Retired local `platform/arc/http2.{ml,mli}` and `build/arc/toolchain-ports/{ocpkg.mod,ocpkg.lock}`, wired `platform/arc/webs_fiber.ml` to `ocamlcc` `main`'s shared `Webs_http2.serve` with `~body_limit` (preserving `561e372`'s per-request limits and custom 413 body), bumped `build/arc/ocamlcc.rev` to `a0d9c43`, and refreshed `ocpkg.lock`. Native build + 16/16 non-DB tests passed (`http2`, `webs-fiber`, `fiber-socket`, `json`, `application`, `process-capture`, `platform-*`, `analytics-journey`, `domain`, `google-auth`, `report-*`, `printable-material`); DB tests `postgresql`/`migration-postgres`/`database-http` are `NOT_RUN` (no local Postgres daemon). |

Multi-arch GHCR toolchain publishing (`a0d9c43`): `.github/workflows/docker.yml` now builds natively on `ubuntu-24.04` (`linux/amd64`) and `ubuntu-24.04-arm` (`linux/arm64`) without QEMU, tests each arch as non-root with `tests/installed_driver.sh`, pushes per-arch digests, and merges `:debian12-<sha>` / `:debian12-latest` manifest lists via `docker buildx imagetools create`. Verified locally on `linux/arm64` Docker (`ocamlcc:smoke-arm64`, exit 0).

[^semantic-tooling]: `docs/semantic-tooling.md`
[^semantic-review]: `docs/semantic-review.md`
[^contracts]: `docs/contracts.md`
[^verification]: `docs/verification.md`
[^proof-solver]: `docs/proof-solver.md`
[^verified-compilation]: `docs/verified-compilation.md`
[^sccp-validation]: `docs/sccp-validation.md`
[^ownership-proofs]: `docs/ownership-proofs.md`
[^library-proofs]: `docs/library-proofs.md`
[^disk-plan]: `docs/disk-usage-plan.md` records the storage baseline and planned comparisons.
[^verification-plan]: `docs/verification-plan.md` records implementation status and the original proposal.
[^proof-diagnostics]: `lib/proof_diagnostics.ml` handles source diagnostics in checks and builds.
[^design-doc]: `docs/design.md` §6 describes the verification architecture.
[^bounds-test]: `test/bounds_test.ml` contains the `edge` and `plus_one` regression cases.
[^pipeline]: `lib/pipeline.ml` selects 63-bit integers by default and 31 bits for embedded C.
[^nrf52840-spec]: Nordic's product specification lists the processor and FPU.
[^rp2040-spec]: Raspberry Pi's product specification lists the processor.
[^cortex-m-probe]: The fixture README documents the SDK apps, simulator runners, and reproduction commands.
