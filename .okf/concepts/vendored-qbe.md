---
type: Concept
title: Vendored QBE
description: QBE 1.3 as an out-of-tree vendored source drop under vendor/qbe, built by ninja for all targets with PIC and Windows ABI support.
tags: [qbe, vendor, build, pic]
status: stable
generated:
  by: codex/gpt-6
  at: 2026-12-19T09:45:28Z
sources:
  - id: qbe-upstream
    resource: https://c9x.me/compile/release/qbe-1.3.tar.xz
    title: QBE 1.3 release tarball
  - id: build-ninja
    resource: ../build.ninja
    title: Top-level ninja build pipeline
  - id: signed-division
    resource: ../vendor/qbe/simpl.c
    title: Constant signed division before instruction selection
  - id: allocations
    resource: ../vendor/qbe/util.c
    title: Function arena and symbol interning allocations
  - id: arm64-address
    resource: ../../vendor/qbe/arm64/isel.c
    title: ARM64 indexed and scaled memory operands
  - id: arm64-pair
    resource: ../../vendor/qbe/arm64/emit.c
    title: ARM64 paired register saves and restores
  - id: arm64-tests
    resource: ../../tests/qbe_arm64_immediates.sh
    title: ARM64 assembly checks and native execution
---

# Schema

`vendor/qbe/` is a plain source drop of the **official QBE 1.3 release**
(`https://c9x.me/compile/release/qbe-1.3.tar.xz`); its `.git` directory is
not committed — to re-vendor a different version, download the release
tarball and replace the tree[^qbe-upstream].

QBE compiles out-of-tree: objects land in `build/qbe/`, `config.h` is
generated into `build/qbe/` by `tools/gen-config.sh` (mirroring the logic in
`vendor/qbe/Makefile`), and all target generators (`amd64_sysv`, `amd64_apple`,
`amd64_win`, `arm64`, `arm64_apple`, `arm64_apple_ios`, `rv64`) are compiled so target selection
stays a runtime choice of the `qbe` driver. QBE 1.3 adds `gvn.c`, `gcm.c`,
`ifopt.c`, `amd64/winabi.c`, upstream `R18`/`IP1` reservation (plus `IP0` in
`RGLOB` on ARM64 so LL/SC scratch sequences never clobber `x18`),
`extern $sym` PIC addressing (`:got:`/`:got_lo12:` on ELF arm64,
`@gotpcrel`/`@plt` on ELF amd64, `@gotpage`/`@gotpageoff` on Apple arm64,
`la` on rv64), and inline atomic reference-count instructions (`atincw`,
`atdecw`).

# CFG optimization

`Qbe_il.optimize_blocks` rewrites local branch conditions and merges
identical void-call or store suffixes. Sibling arms can share void-call
tails with up to two differing operands when the saved instructions
outweigh the extra edge and phi copies. Phi inputs in the successor are
rewritten to use the new common predecessor. Hot loop bodies, cold paths,
and source-location order constrain sharing. Wide phis are split last.
The function takes blocks and a fresh-name supply and returns both.

# Signed division by literals

The QBE simplifier lowers signed long division and remainder by nonzero
non-power-of-two literals to a reciprocal multiply with sign correction.
The high half of the product uses `smulh` on ARM64, `mulh` on RV64,
and one-operand `imulq` on AMD64. The AMD64 selector exposes the fixed
register constraints to the allocator. Both the standalone driver and
the in-process library run this simplifier before instruction selection.
ARM64 uses immediate operands for shift counts within the instruction
width. The SSA grammar stays the same.[^signed-division]

# ARM64 immediates

The selector keeps 12-bit integer add and subtract literals in the
instruction, including the shifted form. Negative values swap add and
subtract. AND, OR and XOR use encodable bitmasks at the operation's word
width. Other literals still go through register allocation.

For unboxed positive floating-point zero the selector uses `fmov` from
the zero register. The compiler checks the bits so negative zero retains
its sign. Arithmetic with zero still executes, including in the Batteries
compensated sum.

For 64-bit array elements the selector combines an adjacent left shift
by three, address addition and load into one indexed `ldr`. The shifted
offset and address must each have a single use. The allocator still sees
both the base pointer and the index. For constant field offsets, loads
and stores can absorb a preceding single-use address addition. The
offset must be a nonnegative multiple of the access width and fit in
12 bits after scaling. Frame addresses and shared temporaries keep
their original computation.[^arm64-address]

When the final instruction compares an integer register with zero and
the branch tests equality or inequality, the emitter uses `cbz` or
`cbnz` with the original register width. Both have the same range as
the conditional branch. Distant targets still use an inverted short
branch around an unconditional jump.[^arm64-pair]

The prologue and all exits use the same register slots. Two saved
integers or two saved floating-point registers can share an `stp`
or `ldp` when the lower slot is within 504 bytes of the frame pointer.
Larger offsets and unpaired registers use the existing single-register
path.[^arm64-pair] `ninja test_qbe_arm64_immediates` checks ARM64 ELF
and Apple assembly, then executes the cases on a native ARM64 host.[^arm64-tests]

# Call boundaries and register pressure

Global code motion already prefers the latest block at equal loop depth.
Within an unannotated block, the scheduler can delay a cheap, pure
instruction until its first use after a call when its operands are
already live across that call. Argument groups and tail calls retain
their ordering.

The spill pass can recreate a cheap integer literal or a same-class copy
of one instead of reloading it. This applies to single-definition
temporaries with uses confined to one block and no phi edges. The
allocator still assigns a slot when the selected instruction needs a
memory operand.

# Cold block placement

The standalone driver and embedded library lay out allocated blocks before
assembly emission. The entry stays first. Halt blocks, exception cleanup,
finalizer polls, inline ARC release slow paths, and the locked paths for
mutable fields shared by threads (`arc_shared`) go after the hot blocks.
The layout follows hot successors inside loops and retains reverse
postorder in acyclic regions. Emitters choose conditional branch polarity
from the new fall-through edge. Blocks retain their CFG edges and IDs.
Functions with source locations retain reverse postorder.

# ARM64 conditional branch reach

Generated initializers such as Uucp 17.0.0's Unicode block tables can exceed
the ARM64 conditional branch's signed 19-bit word displacement. The ARM64
emitter computes conservative upper bounds on block offsets. It retains the
direct conditional form when the bound proves the target is in range. For
longer edges it inverts the condition to skip an unconditional branch to
the target. The longer form uses the ordinary unconditional branch's
signed 26-bit word displacement.

`ninja test_qbe_arm64_long_branch` assembles and runs both forward and
backward long edges on native ARM64. On macOS ARM64, the original emitter
failed to assemble both edges. With the fix, the test passed and the
unchanged four-unit Uucp reproducer built through `ocpkg` and printed `342`.
[Package compatibility](/concepts/package-catalog.md#compatibility-evidence)

# Tail calls

The vendored IL accepts `tailcall` as a terminator. Parsing creates a
pinned `Otailcall` and a successor-free `Jtail`. Global code motion
schedules the full argument group last, after any sunk computations.
ABI lowering classifies the outgoing arguments. ARM64 and AMD64 SysV or
Apple can store 64-bit stack arguments in the declared incoming slots
when they fit. Register allocation preserves the register arguments and
any indirect target through the exit. Each emitter restores its frame
and branches directly or through a caller-saved scratch register.
[Native tail calls and recursion elimination](/concepts/tail-calls.md)

# Implementation status

Function-owned QBE allocations share zero-filled arena chunks. On macOS
and Linux the assembler unmaps the chunks at the end of each function
or data definition, keeping one small chunk for the rest of the input.
Embedded compilation releases the spare chunk and interned symbols between
calls. Parser reset releases token and temporary-name storage on success
and failure.[^allocations]
The [compile-memory measurements](/concepts/compile-memory.md#qbe-function-arenas)
cover the standalone library and both compiler toolchains.

# Atomic reference-count ops (`atincw` / `atdecw`)

`vendor/qbe` extends the SSA IR with two 32-bit atomic refcount instructions (`Oatincw`,
`Oatdecw`) for inline Perceus ARC retain/release codegen: `atincw %ptr` atomically
adds `1` to `*(uint32_t *)%ptr`, and `%last =w atdecw %ptr` atomically subtracts
`1` and returns `1` iff the previous value was `1` (otherwise `0`, with acquire
synchronization on the last-drop path):

- **Barriers & liveness**: `load.c` stops backward load forwarding across
  `isatomic(i->op)` (`Oatincw`/`Oatdecw`). AMD64 instruction selection and
  register allocation preserve the memory decrement even when its boolean
  result is unused. The regression checks the dead-result function separately
  on both AMD64 SysV and Apple.
- **ARM64 targets**: `Target.lse` distinguishes Apple macOS/Simulator
  (`arm64_apple`, `.lse = 1`, emitting LSE `stadd` / `ldaddal` + `dmb ishld` +
  `cmp wN, #1; cset wOut, eq`) from `arm64_apple_ios` (`.apple = 1, .lse = 0`
  for baseline iOS `-arch arm64` compatibility without LSE) and generic Linux
  `arm64` (`.lse = 0`), which emit LL/SC `ldxr`/`stxr` and `ldaxr`/`stlxr` loops
  using `IP0`/`IP1` (`w16`/`w17`, reserved in `RGLOB` so `x18` stays untouched).
- **AMD64 & RV64**: `amd64` lowers `atincw` to `lock addl` and `atdecw` to
  `lock subl`. It emits `sete` and `movzbl` only when the decrement result is
  used (`amd64/isel.c`, `amd64/emit.c`). `rv64` emits `amoadd.w` and
  `amoadd.w.aq` (`rv64/emit.c`).
- Verified across all seven QBE targets by `ninja test_qbe_atomic_rc`
  (`tests/qbe_atomic_rc.sh`) and `tests/driver_test.ml` (`ios-xcframework`).

QBE 1.3 is now embedded directly inside `occ` via `build/qbe/libqbe.a`
(`vendor/qbe/qbe_lib.{h,c}` + `lib/qbe_embed.{ml,mli}` + `lib/qbe_embed_stub.c`).

[^allocations]: `alloc` shares function-lifetime arena chunks and `qbe_util_reset` releases the interning table.
`occ build` defaults to in-process QBE code generation with full per-invocation
state reset (`parse`, `util`, `emit`, and per-backend label counters) and
`setjmp`/`longjmp` error trapping guarded by a mutex; `--qbe <path>` remains
available as an explicit external-binary override, and standalone
`build/qbe/qbe` is still built for debugging and QBE-level tests.
`Qbe_il.to_string` emits `extern $sym` inside function bodies for external
and exported symbols (while keeping non-exported local data/functions direct
PC-relative), enabling `-shared -fPIC` `.so`/`.dylib` builds without text
relocations. (See [roadmap](/concepts/roadmap.md)).

[^qbe-upstream]: The official git repo (`c9x.me/git/qbe.git`) is not
    cloneable over its dumb-HTTP gateway; releases are fetched as tarballs
    instead.
[^signed-division]: `test_qbe_signed_division` inspects six assembly targets
    and verifies the signed arithmetic on the host.
[^arm64-address]: `seloffset` and `selindex` in `vendor/qbe/arm64/isel.c`.
[^arm64-pair]: `calleesaves` in `vendor/qbe/arm64/emit.c`.
[^arm64-tests]: `tests/qbe_arm64_immediates.sh` exercises memory and frame offset limits.
