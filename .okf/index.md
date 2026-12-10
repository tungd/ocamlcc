---
okf_version: "0.2"
---

# ocamlcc — Knowledge Bundle

Living knowledge for the ocamlcc project: an AOT compiler backend for OCaml
targeting vendored [QBE](/concepts/vendored-qbe.md), paired with a
Perceus-ARC runtime, platform hooks, and Wren-style stackful fibers.

Start with the canonical design document at `../docs/design.md`, then follow
links into the concepts below.

## Concepts

| Concept | Status | Summary |
|---------|--------|---------|
| [/concepts/getting-started.md](/concepts/getting-started.md) | stable | Build, smoke-test, and navigate the project. |
| [/concepts/compiler-pipeline.md](/concepts/compiler-pipeline.md) | stable | The four-stage compilation architecture. |
| [/concepts/compile-memory.md](/concepts/compile-memory.md) | draft | Cold compile-time RSS benchmarks for host and Stage 2 tools. |
| [/concepts/tail-calls.md](/concepts/tail-calls.md) | stable | Native tail-call ABI, closure ownership, and stack verification. |
| [/concepts/native-ppx.md](/concepts/native-ppx.md) | stable | Binary AST rewriting, host drivers, and Jsont deriving. |
| [/concepts/build-pipeline.md](/concepts/build-pipeline.md) | stable | How Ninja builds the host OCaml tools, vendored QBE, and the C runtime. |
| [/concepts/value-representation.md](/concepts/value-representation.md) | stable | Tagged 63-bit immediates vs. heap ARC objects. |
| [/concepts/vendored-qbe.md](/concepts/vendored-qbe.md) | stable | QBE as an out-of-tree vendored dependency. |
| [/concepts/perceus-arc.md](/concepts/perceus-arc.md) | stable | Freestanding slab allocator, Perceus ARC, and weak refs (Phase 2). |
| [/concepts/memory-views.md](/concepts/memory-views.md) | draft | Bigarray scalar specialization and retained native memory views on ARM64/AMD64 Linux/macOS. |
| [/concepts/arc-finalizers.md](/concepts/arc-finalizers.md) | draft | Finalizer ownership, resurrection and cycle collection. |
| [/concepts/wren-fibers.md](/concepts/wren-fibers.md) | stable | Stackful fibers, shadow stack, and async poller (Phase 3). |
| [/concepts/platform-abstraction-layer.md](/concepts/platform-abstraction-layer.md) | stable | Platform hooks, runtime profiles, and the Linux archive probe. |
| [/concepts/roadmap.md](/concepts/roadmap.md) | stable | Design goals, compiler and runtime progress, and remaining work. |

| [/concepts/stdlib-compatibility.md](/concepts/stdlib-compatibility.md) | stable | Upstream stdlib overlays and native test execution. |

| [/concepts/package-catalog.md](/concepts/package-catalog.md) | draft | Locked package recipes, verified vendoring, incremental builds, and standalone bundles. |
| [/concepts/self-hosting.md](/concepts/self-hosting.md) | draft | Stage 0 through Stage 3 self-hosting, fixed-point verification, and reusable Stage 2 outputs. |

## Maintenance

This bundle is maintained in-repo: when code changes, update the affected
concepts in the same pass and append a dated entry to [log.md](log.md).
Validate with the OKF v0.2 checker before committing.
