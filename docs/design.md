# OCamlCC design

## 1. Executive Summary

OCamlCC compiles OCaml applications and libraries to native code. The
`occ` driver combines the official OCaml frontend, a Perceus-style ARC
pass and QBE. The `ocpkg` tool manages project dependencies, builds,
tests and editor configuration.

The [roadmap](../.okf/concepts/roadmap.md#development-priorities) connects
everyday development tools to optional formal verification. Sections 3–5
describe the implementation. Section 6 describes how developers and coding
agents can use the same compiler information to inspect changes, specify
behavior and check proofs.

## 2. Core Goals & Non-Goals

### Goals

1. **Keep ordinary OCaml useful on its own.** Reuse OCaml syntax, type
   inference, modules and interfaces. Let projects adopt contracts one
   module at a time.
2. **Make changes reviewable.** Expose source locations, public signatures,
   callers and inferred behavior to editors and command-line tools.
3. **Check the intended behavior.** Make specifications, assumptions and
   outstanding proof obligations visible independently of implementation
   changes.
4. **Build native applications and libraries.** Use ARC for memory management,
   stackful fibers for cooperative tasks, and C bindings for native hosts.
   Keep target SDKs and system libraries explicit in cross builds.
5. **Support hosted and embedded execution.** Use OS services for Linux and
   macOS. Let a board SDK supply startup and I/O for the embedded C subset.
6. **Make memory costs predictable.** Account separately for allocation,
   live data, allocator capacity and external buffers. Explain what keeps
   a value alive and where ownership transfers.
7. **Use fewer tokens per change.** Answer a focused query with the relevant
   facts, their evidence and any gaps. Let the reader request the call path
   or proof details separately. Measure runtime speed against application
   needs alongside these costs.
8. **Limit disk growth across worktrees.** Reuse unchanged artifacts,
   preserve independent debug sessions and account for shared storage
   when measuring a build. The [disk usage plan](disk-usage-plan.md)
   covers cache identity, concurrent readers and reclamation.

### Non-Goals

- Model-specific syntax, provider integrations, schema derivation, validation
  and application-specific effect libraries belong in the package ecosystem.
- Binary compatibility with legacy opam C stubs that depend on the upstream
  garbage collector and its root management macros.
- OCaml 5 multicore domains and multi-shot continuations. The Fiber scheduler
  runs cooperative tasks on the calling OS thread.

## 3. System Architecture

```
  OCaml Source (.ml / .mli)
            │
            ▼
┌───────────────────────────────────────┐
│  1. Official OCaml Frontend           │
│     (compiler-libs: Parse, Typecheck, │
│      GADT/Module Desugar → Lambda IR) │
└───────────────────────────────────────┘
            │
            ▼
┌───────────────────────────────────────┐
│  2. Middle-End (Pure OCaml)           │
│     • ANF Conversion & Closure Conv.  │
│     • Perceus ARC (dup/drop/reuse)    │
│     • Shadow-Stack Fiber Lowering     │
│     • Error-Return Exception Lowering │
└───────────────────────────────────────┘
            │
            ▼
┌───────────────────────────────────────┐
│  3. Code Generation (QBE 1.3)         │
│     • SSA & Phi-Node Emission (.ssa)  │
│     • Self-Tail-Call Loop Lowering    │
│     • PIC / Mach-O / ELF Assembly (.s)│
└───────────────────────────────────────┘
            │
            ▼
┌───────────────────────────────────────┐
│  4. Platform Linker & FFI Packager    │
│     • Clang / NDK / Xcode Toolchain   │
│     • Auto-generated C Header (.h)    │
│     • Freestanding ARC + Fiber C Lib  │
└───────────────────────────────────────┘
```

## 4. Technical Design Specifications

### 4.1 Frontend & IR Extraction

- Link directly against compiler-libs.common and compiler-libs.bytecomp
  (Typemod, Translmod) to consume typed, pattern-match-compiled
  Lambda.lambda trees.
- Use OCaml's type system, modules, functors,
  polymorphic variants and GADTs during typechecking. Each backend
  supports a subset of the resulting Lambda operations.

### 4.2 Value Representation & Perceus ARC

The following layout applies to the hosted QBE path. The
[embedded C backend](../.okf/concepts/compiler-pipeline.md#embedded-c-emission)
uses 31-bit integers and a separate runtime.

The low bit distinguishes immediate values from pointers. An odd word
encodes an integer, boolean or constant constructor. A heap object has a
16-byte [ARC header](../runtime/arc.h) that records its reference count,
tag, scan metadata, size and runtime bookkeeping.

The [ARC pass](../.okf/concepts/perceus-arc.md#middle-end-arc-pass) inserts
retains and releases using liveness information. A uniquely owned block can
supply storage for a new constructor when its layout permits reuse. Programs
can break reference cycles with `Weak.t` or opt into trial-deletion collection.

### 4.3 Exception Handling

The compiler lowers `raise` and `try ... with` to an implicit error return
channel. Callers check the exception slot after calls that may raise. The ARC
pass inserts releases on exceptional paths as well as normal returns. A future
proof of this transformation must account for both paths.

### 4.4 Wren-Style Stackful Coroutines

- Each Fiber is a standard ARC-managed heap object owning a contiguous shadow
  value stack (storing live heap pointers across suspension points) and a
  caller link for asymmetric yield and symmetric transfer.
- **Suspension and cleanup.** Calls that may suspend need shadow roots for
  live values. When the runtime destroys an abandoned fiber, it releases
  the values held in those slots before freeing the stack.
- **Event polling.** The scheduler waits for descriptor readiness with
  kqueue on macOS and epoll on Linux.

### 4.5 Platform Abstraction Layer (pal.h)

The [platform abstraction layer](../runtime/pal.h) provides page allocation,
monotonic time, event polling, context switching and descriptor operations.
Hosted standard library primitives also call libc, libm and pthreads directly.
The [runtime profiles](../.okf/concepts/platform-abstraction-layer.md#runtime-profiles)
describe which services the host provides.

The [compatibility notes](../.okf/concepts/stdlib-compatibility.md)
describe public method dispatch, effect handlers and the limits of the
runtime. Debug builds support [exception backtraces](../.okf/concepts/exception-backtraces.md).
`Sys.signal` currently uses a stub.

## 5. Cross-Compilation & Mobile FFI Workflow

`occ bindgen` reads a typed interface and generates a C header and shim
for supported exports. The driver can package iOS device and simulator
libraries with the Xcode SDKs. Linux cross builds need a target toolchain
and, for system dependencies, the corresponding libraries and headers.

See the [driver examples](../README.md#usage) and
[Linux cross builds](../.okf/concepts/build-pipeline.md#linux-cross-builds).
The driver recognizes `android-arm64` and `android-x86_64` for NDK builds.
Android application packaging remains separate.

## 6. Verification architecture

The [roadmap](../.okf/concepts/roadmap.md#development-priorities) connects
the tools below. Ordinary builds need no prover.

### 6.1 Share the typed program

[Workspace.inspect](../lib/workspace.ml) prepares the locked dependencies,
rewriters and temporary interfaces in dependency order. The frontend exposes
each typed signature and implementation to a visitor while its typing
environment is still available.

```text
OCaml source and optional interface contracts
                  |
          OCaml Typedtree   ---> semantic index and review
            /             \
  Lambda, ANF, ARC        symbolic execution
          |                       |
    QBE or embedded C      guarded obligations
                                  |
                         Z3 and Lean replay
```

[Semantic queries](semantic-tooling.md) use resolved paths and source
locations. [Review](semantic-review.md) also uses conservative effect
estimates from ANF. A missing estimate is unknown. Proofs use an explicit
model of the supported operations in [Proof_ir](../lib/proof_ir.ml).

### 6.2 Specify and check a property

A module author can specify the bounds of a result in an interface.
The [contract parser and runtime checks](contracts.md) support this
[Gospel](https://github.com/ocaml-gospel/gospel)-style example. A runtime
check covers calls that actually execute.

```ocaml
val midpoint : int -> int -> int
(*@ r = midpoint low high
    requires 0 <= low <= high
    ensures low <= r <= high
    ensures r - low = (high - low) / 2
*)
```

With 63-bit OCaml integers, `(low + high) / 2` returns `-1` when both arguments
are `max_int`. The result violates the first postcondition. With the same
precondition, `low + (high - low) / 2` avoids the overflowing sum. The
second postcondition specifies rounding and rules out always returning
`low`.

[Verification](verification.md) lowers a pure subset of typed functions to
guarded verification conditions. Implementation arithmetic wraps at 63 or
31 bits. Contract arithmetic generates additional overflow checks. Array
reads, division and option access generate safety obligations where the
operation executes. The solver backend uses SMT-LIB with bit-vectors and
arrays. The verifier reports a failing input, timeout or unsupported
operation separately from a successful check.

`Proof_check` collects declarations, follows typed helper calls and
evaluates independent obligations. `Proof_diagnostics` reports findings
through the OCaml diagnostic printer for checks and builds. The default
mode warns. Strict mode stops before linking. A unit cache hit reuses
generated code while the verifier still sees the current contract and
body. `ocpkg prove` formats all results from the same engine, including
successful checks and the assumptions behind conditional ones.

### 6.3 Review and reuse proof results

Use `ocpkg diff HEAD` to review the public declaration and canonical
contract alongside inferred effects and caller impact. Local assertions
can supply lemmas and inductive invariants. The [solver](proof-solver.md)
keys successful checks by the formula and executable fingerprints. Its
exports support both interactive SMT sessions and editable Lean theorems.

### 6.4 Extend verification into the compiler

[Bounds-check elimination](verified-compilation.md) uses replayable numerical
certificates. A [Lean model](../proofs/Bounds.lean) proves preservation of
values and exceptional outcomes for a pure fragment. A separate interpreter
checks [integer constant folds](sccp-validation.md) when enabled.
An [ownership checker](arc-validation.md) can check the ARC pass's output
for every compiled function. [ARC preservation checks](ownership-proofs.md) model transfers, reuse,
exception cleanup, fiber disposal and native calls.

Source proofs still trust their translation, compiler and runtime. The
models describe selected rules. Connecting every concrete implementation
step to these models and proving backend correctness remain open.

### 6.5 Verification across module boundaries

The [implementation plan](verification-plan.md) extends interface contracts
to the services a function can use. Infer behavior from typed calls and
check it against an optional declaration. Keep the inferred behavior, the
author's specification and the verifier's verdict separate. A caller must
be able to see which dependencies its proof trusts.

First-party libraries such as `arc-unix` keep contracts in their `.mli`
files. For third-party code, a sparse `.mlc` file attaches clauses to the
public signature selected by the package lock. The same facts feed
verification and semantic review. In particular, a declaration supplied
by a third party cannot justify removing a runtime check.

## 7. Key Risks & Mitigations

| Risk | Impact | Mitigation |
|------|--------|------------|
| Stack growth across wide tail calls | Calls that need more stack argument space than the current entry received can grow the native stack. | Keep self and intra-SCC recursion in explicit QBE loops. On ARM64 and AMD64 SysV or Apple, reuse incoming stack slots for eligible 64-bit tail-call arguments. |
| Hidden reference cycles | Mutable records/closures forming cycles will leak under pure ARC. | Provide Weak.t in core stdlib, emit compiler warnings on cyclic `let rec` value definitions, and include an opt-in trial-deletion cycle collector. |
| Shadow-stack overhead on deep call chains | Pushing every live pointer on yielding call paths adds memory traffic. | Run static yield-effect inference so only functions that can transitively suspend emit shadow-stack spills; keep leaf/pure functions purely in registers. |
