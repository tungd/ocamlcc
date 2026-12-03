---
type: Concept
title: Native tail calls and recursion elimination
description: Same-function backedges, native tail jumps, stack argument reuse, and consuming closure application under ARC.
tags: [compiler, qbe, arc, fibers, tail-calls]
status: stable
generated:
  by: codex/1
  at: 2026-12-02T03:47:15Z
sources:
  - id: lowering
    resource: ../lib/codegen_expr.ml
    title: Direct application and loop lowering
  - id: application
    resource: ../lib/codegen_apply.ml
    title: Closure application and native tail dispatch
  - id: ownership
    resource: ../lib/arc_pass.ml
    title: ARC ownership transformation
  - id: runtime
    resource: ../runtime/closure.c
    title: Consuming runtime application
  - id: qbe
    resource: ../vendor/qbe/doc/il.txt
    title: Vendored QBE intermediate language
  - id: tests
    resource: ../tests/tailcall/run.sh
    title: Native tail-call regression tests
---

# Lowering

Codegen first checks for a same-function or strongly connected component
backedge. Those edges pass values to entry phis inside a single QBE
function and work at any arity. Other saturated calls to known functions,
including imported `DirectApp` targets and forwarding wrappers, can end
the current block with `Qbe_il.Tail_call`. The lowered parameter count
includes any closure pointer, group selector, and padding.[^lowering]

An indirect tail application checks the value tag, closure tag, and
arity before loading the entry pointer. Exact saturation jumps directly
to that entry. The payload offsets used by the inline checks are tied to
the C layout by static assertions.[^application][^runtime]

A partial or over-applied value goes to a generated helper for its supplied
arity. The helper uses local buffers and calls the runtime to normalize
the application. The runtime can return a partial application or a result,
or it can transfer a saturated closure and its arguments into the helper's
buffer. The helper loads the arguments before leaving its frame. It can
reuse stack slots from its own incoming arguments on ARM64 and AMD64
SysV or Apple. This gives chains of saturated PAPs and final-stage
over-applications bounded stack use when the final call fits the helper's
argument area. Earlier over-application stages still have pending arguments to
apply once the first result returns.[^application][^runtime]

# Ownership and control flow

Compiled closure entries consume the closure pointer along with the
ordinary arguments. ARC treats each capture as a view of that owner.
When a captured value must cross a call as an owner, ARC retains the
value before dropping its closure. Self backedges transfer ownership of
the same closure into the next iteration. Known static entries use
immortal wrappers when a first-class closure is required.[^ownership]

Private captured dispatchers may receive captures as owned arguments.
Each backedge follows the ordinary ARC rules for arguments. Escaping
wrappers own the dispatcher closure so a future invocation can use its
captured environment.
[Closure capture and reuse audit](/concepts/perceus-arc.md#closure-capture-and-reuse-audit)

ARC uses consuming entries when a borrowed argument would leave an
owner to release after an otherwise eligible tail call. An active
exception handler, outstanding cleanup, or shadow-stack pop keeps the
call on the ordinary path. A native tail edge forwards the result and
exception state directly to the original caller. The runtime shadows
unused arguments around nonfinal over-application stages and releases
them on exception.[^ownership][^runtime]

Public C `ocamlcc_apply*` functions acquire and release a mutator gate
and retain the borrowed closure before transfer. The raw entries use
the consuming convention on an already active mutator. The generated
closure ABI changed, so compiled ARC objects and archives need to be
rebuilt together with the runtime.[^runtime]

# ABI and tradeoffs

| QBE target | Integer argument registers | Stack arguments on tail calls |
| --- | ---: | --- |
| `arm64`, `arm64_apple` | 8 | 64-bit values that fit the incoming area |
| `amd64_sysv`, `amd64_apple` | 6 | 64-bit values that fit the incoming area |
| `amd64_win` | 4 | Register-only |
| `rv64` | 8 | Register-only |

The compiler compares the final physical parameter count, including the
closure pointer and any dispatcher selector, with the target's register
count and the current entry's parameter count. The ARM64 and AMD64 SysV
backends check the declared incoming area in bytes and store stack
arguments into those slots before restoring the frame. The original
return address stays in place. Calls requiring a larger area use the
ordinary ABI. Vendored QBE rejects variadic tail calls, aggregate returns,
and stack arguments other than 64-bit scalars on the reuse path. The
register allocator keeps the indirect target live alongside the outgoing
arguments.
Each emitter copies it into a scratch register before the shared
epilogue, then jumps through `x17`, `r11`, or `t0`. The ARM64 choice
also satisfies BTI call landing pads and leaves `x16` available to
the epilogue for large frames.[^qbe]

The exact path adds tag and arity checks at each indirect site. A
shared helper per module and supplied arity contains the uncommon
dispatch code. Its temporary array is valid until it has loaded all
outgoing values. The QBE terminator and private closure ABI are both
part of this toolchain's build contract.[^application][^runtime]

# Verification

- `test_qbe_tailcall` generates code for all six QBE targets and runs
  ten-million-step direct and indirect loops on native hosts with a
  512 KiB stack. It exercises every register arity, an indirect jump after
  a 64 KiB frame, and code motion in a tail-call block. The stack argument
  cases also ran on Linux ARM64 and emulated Linux AMD64. The code-motion fixture
  reproduces the QBE spill assertion first seen when compiling Re for
  AutoAgent.
- `test_ocaml_tailcall` runs a million cross-module calls and
  100,000-step closure chains in debug and release. The fiber probes
  run on 256 KiB and check ARC live-object counts, exceptions, suspension,
  captured self loops, PAP saturation, and over-application. The wide
  fixture alternates an imported direct call and a closure call on a
  512 KiB stack, rotating the arguments and checking the ARC live count.[^tests]
- The focused run on 2026-12-02 passed both tail-call suites, the host
  compiler suite, the cycle-collection fixture, and ASan/UBSan on ARM64
  macOS.

## Register-only implementation baseline (2026-11-28)

- `ninja -j1 test asan_test` passed the host, runtime, package, and
  sanitizer suites on ARM64 macOS. The CPS fixture cross-assembled on
  ARM64 ELF, AMD64 ELF, and AMD64 Mach-O.
  A standalone Win64 tail-call fixture produces a COFF object.
  The full OCaml Win64 fixture encounters QBE's existing
  `extern/thread unsupported on amd64_win` restriction. RV64 is
  verified through assembly generation.
- The [self-hosting bootstrap](/concepts/self-hosting.md) produces 438
  bit-for-bit matching SSA and assembly files across Stages 2 and 3.
  The Stage 2 native and sanitizer checks pass.
- The AutoAgent coding suites, provider adapter tests, and Console CLI
  PTY test pass with this toolchain. The provider adapter fixture parses
  the same Cloudflare gateway URL on a worker thread in both binaries.
  LLDB samples 743 Uri and Angstrom entries in each run. The peak sampled
  stack consumption drops from 577,680 bytes and 1,629 frames in the
  previous debug binary to 4,528 bytes and 31 frames in the rebuilt binary.

[^lowering]: `Codegen_expr.apply`, `compile_cexpr`, and `compile_aexpr`.
[^application]: `Codegen_apply.closure` and `tail_apply_entry`.
[^ownership]: `Arc_pass.transform_fun` and `transform_let`.
[^runtime]: Raw application, pending tail-call layout, and public C wrappers.
[^qbe]: QBE jumps, call syntax, target ABI classifiers, and native emitters.
[^tests]: `tests/qbe_tailcall.sh` and `tests/tailcall/`.
