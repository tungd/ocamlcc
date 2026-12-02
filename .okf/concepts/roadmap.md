---
type: Concept
title: Roadmap
description: Development phases, deliverables, and key risks with mitigations.
tags: [planning, roadmap, risks]
status: stable
generated:
  by: codex/1
  at: 2026-12-02T04:53:22Z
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
| 4. Mobile & cross-build CLI | 3–4 weeks | Single-binary driver (`occ build --target ...`), C99 bindings, native library packaging, and cross-target QBE/toolchain orchestration. | Driver and C bindings implemented. QBE embedding and the full mobile workflow remain open. |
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
4. The single-binary goal still needs QBE inside `occ`. Today the driver
   invokes QBE and the target C toolchain. A cross-build also needs a target
   assembler, linker, and the target runtime and system libraries.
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

The prototype reuses the OCaml frontend, ANF lowering, and ARC pass. A
fixture-specific C emitter lowers the resulting retain and release operations
into a single-threaded runtime for acyclic pairs. The C caller links that
runtime and the emitted function as a static archive and owns startup and UART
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

# Key risks

| Risk | Mitigation |
|------|------------|
| Stack growth across wide tail calls | Self and intra-SCC backedges use phis at any arity. ARM64 and AMD64 SysV or Apple tail calls can reuse incoming stack slots. Calls requiring a larger area still use the ordinary ABI. [Tail calls](/concepts/tail-calls.md) |
| Hidden reference cycles leak under pure ARC | `Weak.t` in stdlib; warnings on cyclic `let rec`; opt-in trial-deletion collector. |
| Shadow-stack overhead on deep call chains | Static yield-effect inference — only potentially-suspending functions spill to the shadow stack. |

[^design-doc]: Phases, durations, and risk table mirror `docs/design.md` §6–§7.
[^nrf52840-spec]: Nordic's product specification lists the processor and FPU.
[^rp2040-spec]: Raspberry Pi's product specification lists the processor.
[^cortex-m-probe]: The prototype directory contains the OCaml fixture, emitter, arena, SDK apps, and simulator runners.
