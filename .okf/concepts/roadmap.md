---
type: Concept
title: Roadmap
description: Development phases, deliverables, and key risks with mitigations.
tags: [planning, roadmap, risks]
status: stable
generated:
  by: antigravity/1
  at: 2026-12-02T08:06:00Z
sources:
  - id: design-doc
    resource: ../docs/design.md
    title: OCaml-QBE design document
  - id: nrf52840-spec
    resource: https://docs.nordicsemi.com/r/bundle/ps_nrf52840/page/keyfeatures_html5.html
    title: Nordic nRF52840 product specification
  - id: rp2040-spec
    resource: https://www.raspberrypi.com/products/rp2040/specifications/
    title: Raspberry Pi RP2040 specifications
  - id: cortex-m-probe
    resource: ../tests/embedded_prototype/README.md
    title: Cortex-M library prototype and reproduction commands
---

# Phases

Estimates assume solo development (~5–6 months total)[^design-doc].

| Phase | Duration | Deliverables | Status |
|-------|----------|--------------|--------|
| 1. Lambda → QBE MVP | 4–6 weeks | Lambda IR via compiler-libs; ANF & closure conversion; QBE SSA with self-tail-call loops; native desktop binaries. | **done** |
| 2. Perceus ARC & allocator | 5–7 weeks | Freestanding slab allocator; dup/drop/reuse pass; zero-leak error-return exceptions; Weak.t support. | **done** (`arc_test`, `exn`, `weak_cycle`) |
| 3. Wren fibers & I/O poller | 3–4 weeks | Fiber struct, shadow-stack lowering, deterministic fiber-drop cleanup, kqueue/epoll driver. | **done** (`fiber_test`, `fiber_io`) |
| 4. Mobile & cross-build CLI | 3–4 weeks | Single-binary driver (`occ build --target ...`), C99 bindings, native library packaging, and cross-target QBE/toolchain orchestration. | Driver, C bindings, and in-process embedded QBE implemented (`--qbe` remains an override). Full mobile workflow remains open. |
| 5. Core stdlib port | 3–4 weeks | Multi-module linking + ARC-native Option, Result, List, Array, Bytes, String, Buffer, Hashtbl, Printf, Weak, Fiber, Stdlib. | **done** (`mod_main`, `stdlib_test`) |

# Compiler and runtime work

1. Eligible wide native tail calls on ARM64 and AMD64 SysV or Apple now
   reuse their incoming stack slots. [Tail calls](/concepts/tail-calls.md)
2. Linux and macOS use the normal OS-backed runtime by default. The Linux
   archive probe exercises host-provided startup and platform services for
   the planned embedded profile. [Runtime profiles](/concepts/platform-abstraction-layer.md#runtime-profiles)
3. ARC now reserves its cycle trial table from the number of buffered roots.
   Collection and finalizer latency in hosted applications remains open.
   [Trial table sizing](/concepts/perceus-arc.md#trial-table-sizing)
4. QBE is now embedded in-process inside `occ` (`libqbe.a` + `Qbe_embed`),
   so a standalone `occ` binary compiles `.ml` directly to target assembly
   without an external `qbe` subprocess (`--qbe <path>` remains an override).
   A cross-build still needs a target assembler, linker, and the target
   runtime and system libraries.
   [Build pipeline](/concepts/build-pipeline.md)

Keep automatic ARC and QBE, with Bigarray as the opt-in path for contiguous
data and reusable native buffers on ARM64 and AMD64 Linux and macOS. The
[memory-view implementation brief](/concepts/memory-views.md) records the
ownership contracts, compiler work, FFI changes, and behavioral checks.

# Embedded targets

The primary firmware targets are the Nordic nRF52840 (Cortex-M4 with
FPU)[^nrf52840-spec] and Raspberry Pi RP2040 (Cortex-M0+).[^rp2040-spec]
Both need 32-bit Arm code generation. The current QBE backends target
64-bit architectures, and the runtime port needs a value layout and an
allocator suited to these boards.

The 64-bit Linux archive exercises the [embedded library interface](/concepts/platform-abstraction-layer.md#runtime-profiles)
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
[compiler pipeline](/concepts/compiler-pipeline.md#embedded-c-emission).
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
the same fixture. [Bootstrap verification](/concepts/self-hosting.md#embedded-c-verification)

# Key risks

| Risk | Mitigation |
|------|------------|
| Stack growth across wide tail calls | Self and intra-SCC backedges use phis at any arity. ARM64 and AMD64 SysV or Apple tail calls can reuse incoming stack slots. Calls requiring a larger area still use the ordinary ABI. [Tail calls](/concepts/tail-calls.md) |
| Hidden reference cycles leak under pure ARC | `Weak.t` in stdlib; warnings on cyclic `let rec`; opt-in trial-deletion collector. |
| Shadow-stack overhead on deep call chains | Static yield-effect inference — only potentially-suspending functions spill to the shadow stack. |

[^design-doc]: Phases, durations, and risk table mirror `docs/design.md` §6–§7.
[^nrf52840-spec]: Nordic's product specification lists the processor and FPU.
[^rp2040-spec]: Raspberry Pi's product specification lists the processor.
[^cortex-m-probe]: The fixture README documents the SDK apps, simulator runners, and reproduction commands.
