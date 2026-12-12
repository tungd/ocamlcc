---
okf_version: "0.2"
---

# OCamlCC knowledge bundle

Start with the [roadmap](concepts/roadmap.md) for the eight development
priorities, from compiler feedback and semantic review to optional formal
verification. The repository
design document at `docs/design.md` describes the native toolchain and the
proposed verification architecture.

## Concepts

| Concept | Status | Summary |
|---------|--------|---------|
| [/concepts/getting-started.md](/concepts/getting-started.md) | stable | Build, smoke-test, and navigate the project. |
| [/concepts/compiler-pipeline.md](/concepts/compiler-pipeline.md) | stable | The four-stage compilation architecture. |
| [/concepts/compile-memory.md](/concepts/compile-memory.md) | draft | Cold compile-time RSS benchmarks for host and Stage 2 tools. |
| [/concepts/tail-calls.md](/concepts/tail-calls.md) | stable | Native tail-call ABI, closure ownership, and stack verification. |
| [/concepts/native-ppx.md](/concepts/native-ppx.md) | stable | Binary AST rewriting, host drivers, and Jsont deriving. |
| [/concepts/build-pipeline.md](/concepts/build-pipeline.md) | stable | Ninja host builds, vendored QBE, the C runtime, and Linux cross builds. |
| [/concepts/value-representation.md](/concepts/value-representation.md) | stable | Tagged 63-bit immediates vs. heap ARC objects. |
| [/concepts/vendored-qbe.md](/concepts/vendored-qbe.md) | stable | QBE as an out-of-tree vendored dependency. |
| [/concepts/perceus-arc.md](/concepts/perceus-arc.md) | stable | Freestanding slab allocator, Perceus ARC, and weak refs (Phase 2). |
| [/concepts/memory-views.md](/concepts/memory-views.md) | draft | Bigarray scalar specialization and retained native memory views on ARM64/AMD64 Linux/macOS. |
| [/concepts/arc-finalizers.md](/concepts/arc-finalizers.md) | draft | Finalizer ownership, resurrection and cycle collection. |
| [/concepts/wren-fibers.md](/concepts/wren-fibers.md) | stable | Stackful fibers, shadow stack, and async poller (Phase 3). |
| [/concepts/platform-abstraction-layer.md](/concepts/platform-abstraction-layer.md) | stable | Platform hooks, runtime profiles, and the Linux archive probe. |
| [Exception backtraces](concepts/exception-backtraces.md) | stable | Native source frames and the Printexc interface. |
| [/concepts/roadmap.md](/concepts/roadmap.md) | stable | Development priorities, verification examples and original compiler milestones. |
| [/concepts/stdlib-compatibility.md](/concepts/stdlib-compatibility.md) | stable | Upstream stdlib overlays and native test execution. |
| [/concepts/package-catalog.md](/concepts/package-catalog.md) | draft | Locked package recipes, verified vendoring, incremental builds, and standalone bundles. |
| [/concepts/self-hosting.md](/concepts/self-hosting.md) | draft | Stage 0 through Stage 3 self-hosting, fixed-point verification, and reusable Stage 2 outputs. |

## Maintenance

This bundle is maintained in-repo: when code changes, update the affected
concepts in the same pass and append a dated entry to [log.md](log.md).
Validate with the OKF v0.2 checker before committing.
