---
type: Concept
title: Platform abstraction layer
description: Platform hooks, the normal OS runtime, and the embedded library boundary.
tags: [runtime, c, freestanding, pal]
status: stable
generated:
  by: codex/1
  at: 2026-12-02T05:21:23Z
sources:
  - id: design-doc
    resource: ../docs/design.md
    title: OCaml-QBE design document
  - id: rt-pal
    resource: ../runtime/pal.h
    title: pal.h — platform abstraction layer
  - id: rt-pal-c
    resource: ../runtime/pal.c
    title: pal.c — POSIX/kqueue/epoll PAL implementation
  - id: rt-pal-ctx
    resource: ../runtime/pal_ctx.S
    title: pal_ctx.S — arm64 and x86_64 context switching
  - id: linux-archive-probe
    resource: ../tests/freestanding_linux.sh
    title: Libc-free Linux archive integration test
---

# Schema

`runtime/pal.h` groups platform support under six areas. ARC, fibers,
and the scheduler build on these services.[^design-doc]

1. `pal_page_alloc`, `pal_page_alloc_aligned`, and `pal_page_free` map
   and unmap pages through the platform's POSIX APIs.
2. `pal_abort` — `exit_group` syscall / `__builtin_trap()`.
3. `pal_monotonic_ns` — `clock_gettime`.
4. `pal_poll_wait` — epoll / kqueue / libdispatch.
5. `pal_memcpy` / `pal_memset` — freestanding fallback or platform libc.
6. Minimal libm subset for floating-point intrinsics (resolved at link
   time).

# Status

`runtime/pal.c` implements POSIX `mmap`/`munmap` (`pal_page_alloc`/`pal_page_free`),
`clock_gettime` (`pal_monotonic_ns`), `abort` (`pal_abort`), `memcpy`/`memset`,
non-blocking pipe/fd helpers, `pal_stderr_write`, and real `kqueue` (Darwin/BSD) / `epoll` (Linux)
event polling behind `pal_poller_*` and `pal_poll_wait`. Both `kqueue` and `epoll` share a
fixed-slot `PalWatch`/`PalWaiter` registry keyed by `(gen << 32) | idx` tokens so slots never move
or alias across `watch_free`, multiple waiters on the same `(fd, direction)` queue cleanly in FIFO
order without overwriting `udata`, and `pal_poller_wait` enforces `out_n < max_events` per emitted
event while re-arming any remaining one-shot waiters. Both backends use the
same queue operations to drain readiness, remove matching tokens, and roll
back a failed registration. `runtime/pal_ctx.S` implements callee-saved
register switching (`pal_ctx_make` / `pal_ctx_swap`) for `arm64`, x86-64 SysV, Win64, and RISC-V 64.
The `PalContext` frame is sized per ABI by the `PAL_CTX_REGS` / `PAL_CTX_SP` / `PAL_CTX_PC` ladder in
`runtime/pal.h` (with `_Static_assert`s pinning the byte sizes) so it exactly covers what
`pal_ctx_swap` stores — aarch64 168 B (`x19-x30`, `sp`, `d8-d15`), x86-64 SysV 64 B
(`rbx`, `rbp`, `r12-r15`, `rsp`, `rip`), Win64 240 B (the SysV GP set plus `rdi`/`rsi` and
callee-saved `xmm6`-`xmm15`, restored across switches per the Windows x64 ABI), and RISC-V 64
208 B (`s0-s11`, `ra`, `sp`, `fs0-fs11`). `pal_ctx_make` initializes the `PAL_CTX_SP`/`PAL_CTX_PC`
slots for every implemented ABI (16-byte-aligned top of stack, SysV/Win64 also reserving the
8-byte return slot). The x86 and RISC-V save and restore paths share their
register offsets. `test/pal_ctx_abi_test.ml` checks the expanded assembly for each
ABI against the frame size and slots in `pal.h`. It compiles and runs the
initializer with each ABI's settings to check the two initialized slots
and the zeroed registers.

Synchronous channels, fibers, and stderr output share the PAL descriptor
read and write calls. PAL retries `EINTR`, preserves `errno` for callers,
and maps `EAGAIN` and `EWOULDBLOCK` to a common result. Fibers use that
result to wait for readiness. The synchronous channel primitives handle
full writes and turn descriptor errors into `Sys_error`.

`pal_page_alloc_aligned` provides aligned slab mappings. When the requested
alignment exceeds the system page size, PAL maps extra whole pages and trims
the prefix and suffix. `pal_page_free` releases the retained range using
the requested slab size.

# Runtime profiles

The normal profile is the default for Linux and macOS. The OS-backed
runtime supplies the Stdlib, normal process startup for executables, and
platform I/O and thread support. The same profile can produce a static or
shared library for another OS-backed program.

The embedded profile is planned for code linked into an application or
firmware. The host owns startup, invokes the module initializer, and
supplies the platform services the library needs. A 64-bit archive with
a host-supplied PAL is the first target for this boundary. MCU support also
needs a supported backend and a target-specific runtime port.
The [Cortex-M fixtures](/concepts/roadmap.md#stateful-embedded-library)
exercise host-owned startup with C emitted by `occ` and a fixed RAM arena.
The Pico SDK and Zephyr firmware provide the board startup and UART output.

## Libc-free Linux runtime probe

`test_freestanding_linux` puts compiled OCaml and the core runtime into an
archive. A separate Linux host supplies startup, the PAL, and syscall shims.
The test checks an allocating closure, ARC cleanup, uncaught
exception exit, and ELF program headers. The probe compiles the core runtime
with `-DOCAMLCC_FREESTANDING` and checks that the resulting binary has no
interpreter, dynamic dependencies, or TLS segment.[^linux-archive-probe]
The archive linked and ran on Linux ARM64 and emulated Linux AMD64 on
2026-12-02 using QBE IL emitted by the macOS compiler.

[^linux-archive-probe]: The test selects the Linux ABI, builds the archive,
    and links the host objects with `-nostdlib -static`.
