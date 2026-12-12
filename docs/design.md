# OCamlCC design

## 1. Executive Summary

OCamlCC compiles OCaml applications and libraries to native code. The
`occ` driver combines the official OCaml frontend, a Perceus-style ARC
pass and QBE. The `ocpkg` tool manages project dependencies, builds,
tests and editor configuration.

The [roadmap](../.okf/concepts/roadmap.md#development-priorities) connects
everyday development tools to optional formal verification. Sections 3–5
describe the implementation. Section 6 proposes how developers and coding
agents could use the same compiler information to inspect changes, specify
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

## 6. Proposed verification architecture

The [roadmap](../.okf/concepts/roadmap.md#development-priorities) sets the
order of work. The design below is a proposal. Ordinary builds would continue
to work without a prover.

### 6.1 Share the typed program

[Frontend.compile_unit](../lib/frontend.ml) currently typechecks a module
and lowers it to Lambda. Before lowering, capture the resolved names, types,
source spans and dependencies that tools need. Keep compact records per unit
so the compiler can release each typed tree. Use the same locked dependencies
and PPX expansion as the build.

```text
OCaml source and optional interface contracts
                  |
          OCaml Typedtree
            /             \
  Lambda, ANF, ARC        proposed verification IR
          |                       |
    QBE or embedded C      proof obligations
                                  |
                          automated or interactive provers
```

The same source identities would connect diagnostics, typed holes, callers,
semantic diffs and proof results. Existing [export summaries](../.okf/concepts/build-pipeline.md#persisted-export-summaries)
can inform reviews of suspension and exception behavior. They are conservative
optimization facts. A proof needs an explicit model of the operations it uses.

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

Start with pure functions, algebraic data types, pattern matching and
machine integers. Model the target's width, wraparound and exceptional
operations explicitly. The [bounds example](../.okf/concepts/roadmap.md#from-a-code-change-to-a-proof)
shows why target selection matters. Evaluate [Why3](https://why3.org/) for
generating verification conditions and invoking SMT solvers. Keep the
verification intermediate representation (IR) independent of the solver.
The proof backend remains open.

### 6.3 Review and reuse proof results

Associate each obligation with its source, property, assumptions and target.
Show concrete counterexamples where available. A timeout leaves an open
obligation. Mark unsupported constructs explicitly. Report runtime assertion
results separately from proofs.

A developer or agent can supply a loop invariant, lemma or interactive proof
for an open obligation. Reuse results only when the relevant code, contracts,
dependency assumptions, target semantics and verification tools still match.
Show contract edits and new assumptions alongside the implementation diff so
a reviewer can spot a weakened guarantee.

### 6.4 Extend verification into the compiler

A source proof depends on the translation to logic and on the compiler,
runtime and foreign code honoring the modeled semantics. Start checking that
boundary with individual transformations. For example, when
[Bounds.remove_redundant_checks](../lib/bounds.ml) removes a check, establish
that no reachable access lost an out-of-bounds exception. Later work includes
constant folding, ARC ownership and reuse, cleanup on exceptions and fiber
abandonment, and the foreign function boundary. Each proof should identify
the remaining trusted components.

## 7. Key Risks & Mitigations

| Risk | Impact | Mitigation |
|------|--------|------------|
| Stack growth across wide tail calls | Calls that need more stack argument space than the current entry received can grow the native stack. | Keep self and intra-SCC recursion in explicit QBE loops. On ARM64 and AMD64 SysV or Apple, reuse incoming stack slots for eligible 64-bit tail-call arguments. |
| Hidden reference cycles | Mutable records/closures forming cycles will leak under pure ARC. | Provide Weak.t in core stdlib, emit compiler warnings on cyclic `let rec` value definitions, and include an opt-in trial-deletion cycle collector. |
| Shadow-stack overhead on deep call chains | Pushing every live pointer on yielding call paths adds memory traffic. | Run static yield-effect inference so only functions that can transitively suspend emit shadow-stack spills; keep leaf/pure functions purely in registers. |
