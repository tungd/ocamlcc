---
okf_version: "0.2"
---

# OCamlCC knowledge bundle

Start with the [roadmap](concepts/roadmap.md) for priorities and current
evidence. See `docs/verification.md` for compiler diagnostics and helper calls,
`docs/semantic-review.md` for proof changes and their callers,
`docs/library-proofs.md` for Z3 checks of libraries, runtimes, the package
tool and the HTTP connectors, and
`docs/verification-plan.md` for capability checks, library contracts,
compact review and memory accounting. See `docs/runtime-performance.md`
for the matched runtime, memory and compiler measurements,
`docs/disk-usage-plan.md` for worktree storage and
`docs/design.md` for the current architecture.

## Concepts

| Concept | Status | Summary |
|---------|--------|---------|
| [/concepts/getting-started.md](/concepts/getting-started.md) | stable | Build, smoke-test, and navigate the project. |
| [/concepts/compiler-pipeline.md](/concepts/compiler-pipeline.md) | stable | Compilation stages, scalar workers, module captures and contract checks. |
| [/concepts/compile-memory.md](/concepts/compile-memory.md) | draft | Cold compile-time RSS benchmarks for host and Stage 2 tools. |
| [/concepts/tail-calls.md](/concepts/tail-calls.md) | stable | Native tail-call ABI, closure ownership, and stack verification. |
| [/concepts/native-ppx.md](/concepts/native-ppx.md) | stable | Binary AST rewriting, host drivers, and Jsont deriving. |
| [/concepts/build-pipeline.md](/concepts/build-pipeline.md) | stable | Ninja host builds, vendored QBE, the C runtime, and Linux cross builds. |
| [/concepts/value-representation.md](/concepts/value-representation.md) | stable | Tagged 63-bit immediates vs. heap ARC objects. |
| [/concepts/vendored-qbe.md](/concepts/vendored-qbe.md) | stable | Vendored QBE, ARM64 field offsets and paired register saves. |
| [/concepts/perceus-arc.md](/concepts/perceus-arc.md) | stable | Slabs, borrowed calls, field lifetimes, reuse and weak references. |
| [/concepts/memory-views.md](/concepts/memory-views.md) | draft | Bigarray scalar specialization and retained native memory views on ARM64/AMD64 Linux/macOS. |
| [/concepts/arc-finalizers.md](/concepts/arc-finalizers.md) | draft | Finalizer ownership, resurrection and cycle collection. |
| [/concepts/wren-fibers.md](/concepts/wren-fibers.md) | stable | Stackful fibers, shadow stacks, ordered timers and the I/O poller. |
| [/concepts/platform-abstraction-layer.md](/concepts/platform-abstraction-layer.md) | stable | Platform hooks, runtime profiles, and the Linux archive probe. |
| [Exception backtraces](concepts/exception-backtraces.md) | stable | Native source frames and the Printexc interface. |
| [/concepts/roadmap.md](/concepts/roadmap.md) | stable | Safety, token efficiency, memory predictability, worktree storage and verification milestones. |
| [/concepts/stdlib-compatibility.md](/concepts/stdlib-compatibility.md) | stable | Upstream stdlib overlays, Z3 checks and native test execution. |
| [/concepts/package-catalog.md](/concepts/package-catalog.md) | draft | Locked package recipes, verified vendoring, incremental builds, and standalone bundles. |
| [/concepts/self-hosting.md](/concepts/self-hosting.md) | draft | Stage 0 through Stage 3 self-hosting, fixed-point verification, and reusable Stage 2 outputs. |

## Maintenance

This bundle is maintained in-repo: when code changes, update the affected
concepts in the same pass and append a dated entry to [log.md](log.md).
Validate with the OKF v0.2 checker before committing.
