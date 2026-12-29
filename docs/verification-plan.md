# Verifying changes across OCaml packages

**Status: Milestones 1–6 implemented.** All six milestones below are implemented
in the compiler, `ocpkg`, runtime telemetry, and test suites:
- Milestone 1: `needs { ... }` clauses and static typed-tree capability inference (`Capability_analysis`), tested in `test_host_capability_analysis_test` and `ocpkg_capabilities`.
- Milestone 2–3: Inline `.mli` library contracts (`arc-unix`), third-party `.mlc` packs (`packages/contracts/index`, `packages/contracts/eqaf/0.10/eqaf.mlc`), offline `vendor/.contracts/` digest verification, replacement isolation, pack-only upgrade, and assumption propagation (`Library_contracts`, `Pkg_vendor`), tested in `test_host_library_contracts_test`, `test_host_pkg_vendor_test`, and `ocpkg_library_contracts`.
- Milestone 4: Catalog contract coverage report (`tools/contract-coverage.py`) and callback-effect propagation, tested in `ocpkg_contract_coverage` and `ocpkg_capabilities`.
- Milestone 5: Shared compact summaries (`--compact`, `Semantic_summary`) across `context`/`impact`/`diff`/`prove` and per-definition summary caching (`Summary_cache`, `definition_fingerprint`), tested in `test_host_summary_cache_test` and `ocpkg_summary_cache`.
- Milestone 6: Application ARC memory-lifetime telemetry (`tools/memory-profile.py` over `runtime/arc.h` / `runtime/primitives.c`, `ocpkg_memory_profile`) and proof model extensions for named region writes, aliasing (`writes`, `Array.disjoint`, `old (Array.get ...)`), and descriptor/resource ownership transfer (`opens`/`borrows`/`closes` in `Resource_analysis`), tested in `test_host_proof_region_test`, `test_host_resource_analysis_test`, `test_host_contracts_test`, and `ocpkg_resources`.
- [Compiler diagnostics](verification.md#compiler-diagnostics) now check declared properties during normal checks and builds. Missing Z3 produces an `unknown` finding for SMT obligations. Static capabilities, resource lifetimes and executable contracts remain available. Run `ninja ocpkg_verification` for the CLI tests and `ninja test_proofs` for the solver suite.

## Composing and reviewing contracts

- [Direct calls](verification.md#verify-a-call) check preconditions and reuse
  postconditions with fresh results. `ocpkg_composition`, `ocpkg_call_sites`,
  `ocpkg_imported_values` and `ocpkg_sidecar_values` cover selected callers,
  edited helpers and native assumptions at both integer widths.
  `ocpkg_package_callers` checks the worker and archive reader against
  `Pkg_bounds` and weakens individual guards to exercise the diagnostics.
- [Git review](semantic-review.md) compares verification results, witnesses,
  assumptions and transitive impact. `ocpkg_proof_review` covers a broken
  helper, a repair and a regression visible only with 31-bit integers.
- [Library ownership](library-proofs.md#handle-contracts) covers Unix file
  and socket descriptors, HTTP/2 sessions, Curl easy and multi handles and
  SQLite statements. `ocpkg_handle_contracts` and `ocpkg_http2_contracts`
  check protected use, premature close and leaks on exception paths.

**Original roadmap proposal:** The sections below preserve the design rationale. Today,
[interface contracts](contracts.md) cover module interfaces and sidecar packs,
[proofs](verification.md) check scalar/region obligations and static capabilities/resources, and
[semantic review](semantic-review.md) compares APIs, contracts, verification results, effects and capabilities across revisions.

A developer changes a helper used by a parser. All public types still
match. Can the parser now touch the filesystem? Which call introduced the
change? Does the answer depend on a promise made by a library author?
The first milestone is to answer these questions without reading the
entire dependency tree or annotating every helper.

Start with the filesystem example and its compact report. Use the same
change to measure token use in step 5. Memory accounting in step 6 can
start immediately with existing programs. Neither depends on completing
the catalog rollout in steps 2–4. The [disk usage plan](disk-usage-plan.md)
covers storage and reuse across worktrees, including proof caches.

## 1. Check one capability end to end

Start with a root project and a filesystem lookup. The proposed `needs`
clause gives an upper bound on services used during a call. Omitting it
asks for inference only. An empty set rules out modeled external services.
It says nothing about allocation, mutation, exceptions or termination.

```ocaml
(* parser.mli *)
val accepts : int -> bool
(*@ r = accepts n
    needs {}
    ensures r = (n >= 0) *)

(* parser.ml *)
let accepts n = n >= 0
```

Replace the body with `let _ = Config.present () in n >= 0`, where
`Config.present` calls `Sys.file_exists`. The return expression still
matches the specification. The new call violates the capability restriction.
The value verifier may also report the implementation as unsupported.
Each obligation gets its own result.

```text
Parser.accepts    int -> bool    unchanged
needs {}          conflict       +filesystem
via               Config.present -> Sys.file_exists
ensures           unsupported    unmodeled call
```

1. Extend [Contracts](../lib/contracts.mli) to parse and canonicalize
   `needs` independently of value predicates. Keep existing runtime wrappers
   for executable predicates. A static effect check needs no wrapper or Z3.
2. Resolve calls while [Workspace.inspect](../lib/workspace.ml) has the
   typing environment. Seed filesystem facts from identified primitives.
   In [Project_query](../lib/project_query.ml), keep ARC's raising and
   suspension estimates separate from service use. A reference to a
   function, a partial application and an invocation can have different
   effects. Track module initialization separately.
3. Union possible effects over branches and direct calls. Iterate recursive
   groups to a fixed point. Preserve both known services and unresolved
   edges. Include effects on exceptional paths even if the caller catches
   the exception. Unknown primitives, opaque callbacks and unresolved
   dispatch prevent a closed summary. Add clock and network next.
4. Expose the summary through [Semantic_index](../lib/semantic_index.mli).
   Give `ocpkg prove` a distinct capability obligation. A complete checked
   upper bound within the declaration discharges it under the model. Report
   a possible forbidden service with a call path, even if another edge is
   unknown. A conservative path alone supplies no concrete counterexample.
   Unknowns that could violate the declaration leave the check unresolved.
5. Extend [review](../tests/ocpkg/review.py) and [proof](../tests/ocpkg/prove.py)
   fixtures with the edit above, a shadowed local `Sys`, mutual recursion,
   an unused function value and an opaque callback. Check that removing
   the lookup repairs the reported effect and that a missing fact never
   produces a successful empty-set proof.

## Library contracts

### 2. Read contracts from dependencies

**Choose the format by source ownership.** Write contracts directly in
`.mli` files for projects and libraries we maintain. Reserve `.mlc` for
third-party sources. A local port can contain vendored third-party code.

**First-party example.** Add the following clause beside the existing
declaration in [arc-unix/unix.mli](../packages/ports/arc-unix/unix.mli).
Ship it with the library, updating the recipe's tree digest as for any
other source change. There is no separate contract pack for `arc-unix`.

```ocaml
val gettimeofday : unit -> float
(*@ r = gettimeofday u
    needs {clock} *)
```

Read dependency interfaces before preprocessing strips comments. Bind the
clauses to the resulting public signature and store their canonical form
with dependency metadata. Include the original interface digest in cache
validation so a comment-only change reaches callers even on a warm build.
Allow effect-only clauses on signatures such as `unit -> float` without
adding floating-point arithmetic to the proof model.

**Third-party example.** [Eqaf 0.10](../packages/ports/eqaf/README.md) is
vendored locally. Leave its sources untouched. The proposed file
`packages/contracts/eqaf/0.10/eqaf.mlc` repeats just the declaration being
specified, so a contributor can cover one value without copying the API.

```ocaml
val bool_of_int : int -> bool
(*@ r = bool_of_int n
    ensures r = (n <> 0) *)
```

The [Eqaf implementation](../packages/ports/eqaf/eqaf.ml) uses bit
operations and a representation cast. Matching the signature leaves that
postcondition unproved. The clause also makes no claim about timing.

Ship third-party files and an index together as a **contract pack**.
The original typed signature remains authoritative. A sidecar never enters
the compiler's module search path, generates a `.cmi` or changes visibility.
Both sources of contracts feed the same checks.

- Resolve the package, exported module path and value against the public
  typed signature after wrapping and preprocessing. Check the repeated declaration for
  type equivalence, including argument labels and abstract type identity.
  Support inferred interfaces from `.ml` files. Diagnose missing, private,
  ambiguous and mismatched entries at the sidecar location.
- Reuse the inline parser and canonical form. For each symbol, use the
  upstream contract if present. Deduplicate identical declarations and
  report conflicts without combining or silently overriding them. Other
  symbols remain independent. Omitted entries contribute no facts.
- Show the origin and evidence **per clause**. A declaration is a claim.
  Runtime tests cover observed calls. Inference gives a conservative
  estimate. Proof covers a stated model and assumptions. A caller may rely
  on a checked summary after satisfying its preconditions. Keep any
  explicitly assumed external claims visible transitively and label the
  result conditional. Never promote an assumption to an unconditional
  proof, an ARC optimization or permission to omit a bounds check.
- Test `arc-unix` and [crunch-unix](../packages/ports/crunch-unix/unix.mli)
  in separate workspaces. Both export `Unix.gettimeofday : unit -> float`.
  The inline clause in one must never supply evidence for the other. Exercise a
  wrapped export with Eqaf and an inferred interface with
  [alcotest-stubs](../packages/ports/alcotest-stubs/alcotest_support.ml).

For the first cross-package proof, use a small OCaml fixture with a
supported scalar function. Run it once as a first-party library with an
inline contract and again as a third-party library with a sidecar. Check
each contract against the dependency's typed body, then prove a caller
using the exported summary. Check the call's precondition before using
the postcondition on normal return. Change only the dependency body to break
its guarantee. The caller must lose that evidence even though the
signature still matches.
Exercise this with native and embedded integers. For a C-backed operation
such as the clock example, expose the native assumption at the call site.

### 3. Distribute third-party packs with the catalog

Use the existing [snapshot and vendor workflow](../packages/README.md).
Users should discover matching contracts when adding a dependency without
installing a second copy of the library or contacting another registry.

1. Extend the [recipe and lock formats](../lib/ocpkg_types.ml) with an
   optional pack reference. Index it by package name, version and digest
   of the source recipe excluding the pack itself. Include the source tree,
   input mapping, wrapping, exports, dependencies and preprocessing.
   Record the pack schema, revision and content hash separately. A path
   package or replacement cannot inherit trust from a name match.
2. Ship the index and files in [toolchain bundles](../tools/dist.sh).
   Pin matching packs during resolution, cache by digest and vendor them
   separately from package trees. Verify their bytes offline. Old locks
   select no packs. A newer snapshot cannot silently change a locked proof.
   Missing or stale evidence stays unavailable with a diagnostic. Keep
   ordinary builds usable without packs and reject corrupt pinned data
   during integrity verification.
3. Test offline restoration, tampering, a changed signature, a replacement
   with identical types and a pack-only upgrade. Keep the existing
   `ocpkg diff` restriction on different locks until review can load each
   side's exact inputs. Report pack changes during lock updates meanwhile.

### 4. Cover the current roster incrementally

At revision `dd18c2e`, the [default snapshot](../packages/snapshots/default.snap)
lists 78 recipes, 41 local and 37 archive-based. Nine list no `.mli` input.
Generate a coverage report from each snapshot and its compiled signatures.
List every recipe, source ownership, inline or sidecar coverage, exported
value counts, available clauses by evidence, unsupported cases and missing
interfaces. Distinguish build-time PPX behavior from services used by the
resulting program.

| Order | Packages to start with | What to exercise |
| --- | --- | --- |
| 1 | `arc-unix` inline, `eqaf` sidecar, `crunch-unix` and `alcotest-stubs` as controls | Identity, opaque native calls, scalar specifications and inferred signatures |
| 2 | `fmt`, `astring`, `uutf`, `cmdliner`, `logs` | Shared dependencies, callbacks, formatters and explicit I/O |
| 3 | `bytesrw`, `cstruct`, `jsont`, `curl`, `sqlite3`, `webs` | Buffer ownership, streaming, handles and exceptional cleanup |
| 4 | Remaining snapshot including compiler libraries and PPX | Publish gaps by recipe and symbol, then fill them using the same fixtures |

A third-party contribution includes a sparse file, a source reference and
a fixture that exercises the claim or records why verification is unsupported.
On upgrade, recheck signatures and evidence against the new recipe. Retire
duplicate entries as upstream projects adopt contracts.

For higher-order libraries, express which effects come from a supplied
callback. Test the same traversal with a pure callback and one that reads
a file. Until the analysis can relate callback effects to the invocation,
keep those calls unresolved.

## 5. Reduce the context needed for a change

Use the same summary for `context`, `impact`, `diff` and `prove`. Show the
changed fact, status, source location, one explanation path and affected
caller and test counts first. Keep full paths, assumptions, callers and
solver input available on demand. Preserve existing JSON consumers.

Cache summaries per resolved definition. Include the typed body, target,
analysis version, relevant contracts and imported evidence in the key.
Recompute recursive groups together. Invalidate dependent proofs when an
assumption changes even if the OCaml type stays identical. Compare warm
results with a clean run after unrelated edits, a changed callee and a
pack revision. Report reused checks and edit latency separately.

Replay the same diagnosis and repair with source browsing and with compact
queries. Record the model, tokenizer, input and output tokens including tool
results, retries, elapsed time and whether the same regression test and
proof succeeded. Keep failed attempts visible. A short answer that hides
an unresolved call has lost information.

## 6. Explain memory and resource lifetimes

Start with [ARC counters](../runtime/arc.h) and the existing
[runtime workloads](runtime-performance.md). Sample live bytes, slab count,
reuse and cycle roots before work, at intervals and after releasing results.
Record peak process RSS separately. Report input size, target, thread count,
allocator settings and run-to-run spread. A sampled high point can miss
short peaks. Slab capacity, foreign buffers and live OCaml payloads account
for different costs.

Use a retained slice of a large buffer and repeated parse/discard cycles
to connect growth to allocation sites and retaining owners. Compare with
a copied slice and explicit release. Surface unknown external allocations.
Preserve separate measurements for compiler memory and application memory.

Then extend the proof model with writes to named regions, alias handling
and resource ownership transfer. Start with a descriptor opened, borrowed
and closed on normal and exceptional exits. Exercise escape, double close
and a missing cleanup path. Model these obligations independently of ARC
object lifetime. Only claim static byte bounds for operations whose size,
lifetime and target layout the model covers.

These comparisons inform engineering choices. Record throughput alongside
memory, safety and token costs so a workload's tradeoffs remain visible.
