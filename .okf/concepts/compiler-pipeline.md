---
type: Concept
title: Compiler pipeline
description: The four-stage architecture — official OCaml frontend, middle-end, QBE code generation, packaging.
tags: [compiler, architecture, lambda, qbe]
status: stable
generated:
  by: codex/gpt-6
  at: 2026-12-29T05:14:21Z
sources:
  - id: runtime-measures
    resource: ../../docs/runtime-performance.md
    title: Matched native execution, compilation and parallel samples
  - id: verification-session
    resource: ../../lib/proof_check.ml
    title: Shared typed verification and solver results
  - id: call-sites
    resource: ../../lib/proof_lower.ml
    title: Typed call-site preconditions
  - id: descriptor-analysis
    resource: ../../lib/resource_analysis.ml
  - id: design-doc
    resource: ../docs/design.md
    title: OCaml-QBE design document
  - id: lib-codegen
    resource: ../lib/codegen.ml
    title: Modular ANF-to-QBE code generator (codegen_ctx, codegen_analysis, codegen_expr, codegen_fn, codegen)
  - id: signed-division
    resource: ../lib/codegen_scalar.ml
    title: QBE lowering for tagged and boxed integer arithmetic
  - id: lib-pipeline
    resource: ../lib/pipeline.ml
    title: Typed per-unit compile request and output
  - id: lib-frontend
    resource: ../lib/frontend.ml
    title: compiler-libs frontend wrapper
  - id: lib-anf
    resource: ../lib/anf.ml
    title: Lambda-to-ANF conversion
  - id: lambda-opt
    resource: ../lib/lambda_opt.ml
    title: Pre-ANF Lambda optimization and export analysis
  - id: lambda-clone
    resource: ../lib/lambda_clone.ml
    title: Local procedure specialization for invariant arguments
  - id: bounds
    resource: ../lib/bounds.ml
    title: Difference constraints for checked indexed accesses
  - id: anf-scalar
    resource: ../lib/anf_scalar.ml
    title: Unboxed scalar selection inside ANF
  - id: anf-sccp
    resource: ../lib/anf_sccp.ml
    title: Conditional constant and constructor-tag propagation
  - id: lib-arc-pass
    resource: ../lib/arc_pass.ml
    title: Perceus ARC, reuse, exception-unwind, and yield-effect pass
  - id: lib-embedded-c
    resource: ../lib/embedded_c.ml
    title: Post-ARC C emitter for embedded libraries
---

# Design

The pipeline has four stages[^design-doc]:

1. **Official OCaml frontend** — ocamlcc links against `compiler-libs.common`
   (OCaml `5.5.x` `Unit_info`/`Typemod` APIs) and reuses Parse (syntax),
   Typemod (typechecking, including `.mli` → `.cmi` and `-open <Mod>` via
   `Clflags.open_modules`), and Translmod (Lambda lowering). Module system,
   functors, GADTs, and polymorphic variants all arrive pre-desugared:
   frontend fidelity is free, and unsupported constructs are rejected
   downstream by `Anf`/`Codegen` with a descriptive error.
2. **Middle-end (pure OCaml)** — Lambda optimization and ANF conversion feed
   `Arc_analysis`, which computes call effects and representation facts.
   `Arc_pass` inserts [Perceus ARC](/concepts/perceus-arc.md), shadow-stack
   and exception cleanup using these facts and the local rewrites in
   `Arc_views`.
3. **Code generation** — `Codegen` (split across `codegen_ctx.ml`,
   `codegen_analysis.ml`, `codegen_scalar.ml`, `codegen_expr.ml`,
   `codegen_fn.ml`, and `codegen.ml`) lowers ANF to the
   [QBE IL](/concepts/vendored-qbe.md) model in `Qbe_il`; QBE turns SSA into
   target assembly (including void `arc_retain_val` calls on `GetGlobal`,
   exception/intermediate-closure cleanup on direct over-application,
   explicit zero-divisor guards raising `Division_by_zero` on `Div`/`Mod`,
   `compile_bounds_guarded` / `compile_bytes_slice_bounds_guarded` raising `Invalid_argument` via
   `ocamlcc_raise_invalid_arg_oob`—with consumed RHS release on failed
   `ArraySet`—on out-of-range indexing instead of aborting, inline QBE lowering
   for `BytesGetN`/`BytesSetN` (unaligned 16/32/64-bit loads/stores) and
   `Bswap16`/`BswapBint`, `caml_string_*`/`caml_bytes_*` comparison mapping to
   `caml_{equal,notequal,compare,lessthan,lessequal,greaterthan,greaterequal}`, overflow-safe
   `For` loops that check `iv < ev` / `iv > ev` before stepping, and
   `b.term = None` guards after compiling `While` conditions).
4. **Linking & packaging** — Ninja builds the `occ` executable,
   `build.ninja` archives `build/rt/libocamlrt.a` and
   `build/stdlib/libocamlstdlib.a`, and Phase 4 adds `.mli → .h` C ABI header
   generation and xcframework/AAR packaging.

# Compilation requests

[Native PPX](/concepts/native-ppx.md) expands implementations and interfaces
before dependency scanning. The frontend can typecheck the prepared tree
with the original source locations. PPX and dependency scanning share the
frontend's file parser. Typed frontend entry points use `Misc.protect_refs`
to scope compiler flags and restore the load path after each request.

`Pipeline.Request.t` holds the per-unit source, compiler options, `Build_mode.t`
(`Release` default or `Debug`), `debug_info` toggle (`-g`), and import inputs.
`compile_source` and `compile_file` return `Pipeline.Output.t` with QBE SSA,
the selected or emitted CMI path when available, and cross-unit export facts.[^lib-pipeline]
The CLI, build driver, source-built stdlib, and package planner use the
streaming entry points. They write SSA as the renderer visits data and
functions and receive the CMI path and export facts as metadata. Sealed
symbols use the MD5 of the unstamped SSA stream followed by its export
rows, computed through a temporary file before writing the final SSA.[^lib-pipeline]
The pipeline re-exports both declarations from `Pipeline_types`.
The export policy chooses ordinary code generation, in-process export
collection, or sealed link symbols for separately built objects. Export
leaf and Unicode validation facts are computed before ARC transformation.
Code generation receives the post-ARC program and extracts the fields
needed for emission. When
`debug_info` is enabled, `Anf.lower` records module-local `Location.t`
`(line, col)` pairs in `Anf_ir.program.locs` and codegen emits QBE `dbgfile`
and `dbgloc` instructions (lowered by vendored QBE to DWARF `.file`/`.loc`
directives), gated without mutating `Anf_ir.aexpr` constructors. When `mode` is
`Debug`, `Lambda_opt.optimize` skips constant propagation, local/export
inlining, local ref/aggregate elimination, and `Bounds.remove_redundant_checks`,
and `Qbe_il.optimize_blocks` skips boolean-join/tagged-branch folding while
still splitting wide phis. The CLI and driver pass export facts and CMI paths
directly from the result into publication. An optional summary loader reads
external metadata against the CMI selected by the frontend. It indexes
encoded archive rows by unit and decodes facts on demand. The pipeline
memoizes decoded imports for one lowering request.

Frontend cleanup discards delayed checks, type abbreviation expansions,
and translation state. `Compmisc.init_path` restores the load path and
clears `Env`'s persistent interfaces and declaration tables after the
request. The pinned compiler-libs release exposes this through `Env` and
`Persistent_env`.

# Code generation interfaces

`Codegen_ctx` owns the mutable builder and per-function state. It scopes
nested function emission, static handler labels, try handlers, and raw loop
indices. Its temporary builders allocate result names and emit the corresponding
QBE instructions through the same builder. `Codegen_expr` uses one join
implementation for conditionals, switches, and exception handlers.
`Codegen_scalar` lowers typed numeric operations and Bigarray scalar
accesses. `Qbe_types` declares
the IL that `Qbe_il` renders and optimizes.

QBE constants share the immortal ARC header layout for strings, boxed
numbers, float arrays, structured literals, and static closures. Local closures
and recursive groups use the same capture layout and group-entry registration.
The graph walk uses capture edges to diagnose ownership cycles and tail-call
edges to plan trampolines. String switches test the case length before calling
the runtime's byte equality primitive.
Scalar specialization and ARC share a mapper for the keyed switch arms.
Native code generation uses one allocator call layout for blocks, arrays,
and closures. Native data records and value loads use the same constant
placement rules.

The native and embedded binding generators share C identifier sanitization,
interface loading and typechecking, and the record that holds generated
artifacts. Each generator uses its own calling convention and value
representation. The native generator uses the same C prototype for the
header declaration and shim definition. Its scalar descriptions pair the
OCaml type path with the C spelling, default, and conversions. Within each
generator, tuple and record fields use a shared representation.

ANF lowers float and boxed-width integer arithmetic—as well as the 34 stdlib
`caml_*_float` libm math primitives from `runtime/math_primitives.inc` via
`FloatMath`—to typed unboxed scalar operations so transcendental loops call
C `libm` directly with unboxed `double` values without boxing intermediates.
A `BoxScalar` makes the result an owned OCaml value when needed.
For eligible exported float functions and non-escaping local float helpers,
`Anf_scalar` specializes `Double`-ABI workers (`scalar_params`,
`return_scalar`, `ScalarApp`, `DirectScalarApp`, and optional
`scalar=<symbol>:<params>:<ret>` export summary tokens). A worker returns an
unboxed float only when its normal returns produce fresh, unpublished boxes
or when all calls to a non-escaping local worker consume just the numeric
value. Float parameters can still be unboxed when the result stays boxed.
Immutable local doubles can cross branches, joins and loops without a
box if every use is numeric. A closure capture, publication or other
boxed use on any path preserves the original value for the whole function.
Double-returning workers use `Cast (Double, 0L)` on exception unwind.
`Lambda_opt` simplifies single-exit `Lstaticcatch` bindings, flattens let-RHS
before local inlining, and folds scalar/float constants and `x ** 2.`
(`Codegen_ctx` interns float constants per 64-bit pattern).
`Anf_ir.is_bounded_local` treats pure non-div scalar ops as local work, and
`Anf_scalar.with_entry_poll` sinks non-periodic `PollFinalizers` checks past
pure immediate prefixes and single non-bounded `If`/`Switch` arms so base-case
leaves pay zero poll overhead.
Tagged and boxed-width integer division share the division-by-zero path.
Full-width integer division checks for a divisor of minus one before
issuing the machine instruction.

Export summary rows share a codec for object and archive sidecars. Writers
emit v7 (including optional `borrowed`, `unicode-*`, `scalar=`, and `leaf=` tokens).
Loaders check the object or archive and CMI digests before using
the facts. Older rows without an exception field are read as raising.

# ANF lowering

`Lambda_opt.optimize` owns Lambda optimization and returns the rewritten term
with binder representations, module slots, and export identifiers.[^lambda-opt]
Each `Anf.lower` invocation passes its own immutable environment through
conversion. Expressions and binding right-hand sides share the traversal of
lexical bindings, sequencing, and compiler wrappers. Binding conversion
records each source location during that traversal. The optimizer and
converter share the import lookup for the invocation. `Anf_ir` owns the
common IR and free-variable queries. `Anf_scalar.run` uses the same scalar
operand classification to collect representation demands and rewrite
operands.[^anf-scalar]
Float-array and multi-byte integer reads enter ANF as typed loads. An
explicit boxing operation supplies the OCaml value when a consumer needs it.
The syntax is declared in `Anf_types` and re-exported by `Anf_ir`. ARC and
QBE analyses share its traversal of control-flow children. Each analysis
enters function bodies explicitly, since evaluating a function binding
does not execute its body.
ARC, QBE, and embedded C use the same queries for function free variables
and closure captures. ARC borrowed-entry workers and embedded C follow
references to local function definitions through `Digraph.Reachability`.
ARC uses the shared control-flow traversal to inspect switch arms for
immediacy and borrowed views.
Lambda aggregate lowering and mutable-slot specialization share the traversal
of result positions in bindings, sequences, and branches. These passes keep
ordinary operand evaluation in place.
Boxed arithmetic and shifts carry the integer width and operation separately.
ARC and QBE use those fields to classify and lower the operation.

# Implementation status

The Lambda → ANF → ARC → QBE pipeline works end-to-end (`ninja test`, 24
checked checks spanning ADTs, closures, Perceus ARC, exceptions, cycles,
weak arrays, multi-module linking, PIC `.so`, multi-threaded FFI, `Tupled`
functions + `value let rec`, `float` / `float array` / `int32` / `int64` /
`nativeint` + `Printf`, ARC-native stdlib, and Wren fibers).
Supported Lambda subset: integer/char constants, `float` (`Const_float`,
`+.`/`-.`/`*.`/`/.`/`~-.`/`abs_float`/comparisons/`float_of_int`/`int_of_float`),
`float array` & all-float records (`Const_float_array`, `Pfloatarray`,
`Pgenarray` runtime dispatch, `Pfloatfield`/`Psetfloatfield`), boxed integers
(`int32`, `int64`, `nativeint`, constants, arithmetic, shifts, `Division_by_zero`
-guarded `div`/`mod` avoiding `INT_MIN / -1` traps, comparisons, conversions),
string literals, immortal structured constant blocks (`Const_block`), `let` /
`let mut` / `let rec` bindings (both function `let rec` and value `let rec` via
`caml_alloc_dummy*`/`caml_update_dummy*`), sequences, arithmetic/bitwise/
comparison/boolean primitives, `if/then/else`, `while`/`for` loops, heap blocks
(`Pmakeblock`, `Pfield`, `Psetfield`, `Poffsetref`, `Pisint`, `Pisout`),
arrays/bytes (`Pmakearray`, `Pduparray`, bounds-checked get/set), `match` on
integers, constant constructors, strings, and block constructors (`Lswitch`,
`Lstringswitch`, `Lstaticraise`/`Lstaticcatch`), `Curried` and `Tupled`
functions, closures with free-variable capture, lazy immortal wrappers for pure
functions, partial & over-application (`ArcPap` + `runtime/closure.c`),
top-level (mutually recursive) pure functions with direct saturated calls,
`Ltrywith`/`Praise` exceptions, `Pccall` FFI, multi-module `GetGlobal`, and
direct calls to known Stdlib builtins resolved via
[Builtins](/concepts/compiler-pipeline.md). Everything else fails with an
"unsupported" error naming the construct.

# Bounds checks

The release Lambda pass records signed inequalities from branch predicates
and the limits of inclusive `for` loops. When it reaches a checked access,
it follows those constraints to prove a nonnegative index and an upper
bound that covers the whole element or byte slice. Offsets participate in
arithmetic proofs after the pass establishes that the addition fits the
target's integer range. It uses 63-bit integers for QBE and 31-bit integers
for embedded C. Checked access remains when either proof fails.
The ANF pass can then omit the bounds exception edge for proven accesses.[^bounds]

# Conditional constant propagation

Before ARC insertion, release compilation tracks immediate integers and
known constructor tags through reachable ANF. A static catch joins only
the argument values from reachable raises. Known conditions select a
single arm and unused catch handlers disappear. Mutable slots and calls
keep unknown values, and computations that can raise or have side effects
still run even when their result is known. Debug builds skip this pass.
The pass preserves the program's source-location map.[^anf-sccp]

# Bigarray scalar accesses

ANF carries the operation, rank, kind, layout and bounds-check mode for
Bigarray accesses. A concrete float32 or float64 Array1 store accepts raw doubles
from nested reads and arithmetic. A backwards scan of consecutive
`let` bindings also selects raw loads and arithmetic results when every use accepts a
double in the same chain. Captures and other boxed uses keep the existing
OCaml value. ARC borrows the arrays, checks for exceptions after
access, and excludes raw temporaries from reference counting and shadow
frames. QBE emits double addition, subtraction, multiplication, or division between
the typed load and store helpers. Float32 converts at the buffer boundary. Inline and scalar-only named float conditionals use a double phi and keep the selected
result out of ARC ownership tracking. See [memory views](/concepts/memory-views.md).

Int32, int64, and nativeint Array1 stores also propagate scalar demand through
straight-line loads, wrapping arithmetic, negation, bitwise operations, and
shifts, signed division, and remainder. These produce
QBE words for int32 and longs for int64 and nativeint. Scalar-only
conditionals, variant switches, and static catches join results using a phi
of the same width. Static catch arguments retain the ordinary OCaml value
ABI. ARC releases any boxed branch operand after the compiler extracts
its scalar value. Signed
relational and three-way comparisons may take raw inputs and produce
tagged bool or int results. Integer conversions share the signed widening,
narrowing, and tagged-int instructions used by the boxed path. The
demand scan selects a binding only when its scalar uses agree on the
representation and the binding has no boxed use.

# Constant integer division

Release code generation lowers division and remainder by signed powers of
two to shifts, with a sign bias for truncation towards zero. Divisors of
`1` and `-1` reduce to identity, negation, or zero at the operand width.
Other nonzero int32 literals use a signed reciprocal multiply in a 64-bit
temporary. The quotient uses arithmetic shifts and a sign correction. The
remainder uses the quotient and subtracts its product with the divisor.
ARC classifies a typed nonzero literal divisor as non-raising. Dynamic
and zero divisors retain the runtime exception path. The stock-OCaml
differential test covers signed boundaries and zero in both build modes.[^signed-division]
The [QBE simplifier](/concepts/vendored-qbe.md#signed-division-by-literals)
lowers the remaining non-power-of-two tagged, int64, and nativeint literals.

# Integer array scans

After promoting local refs, `Lambda_loop_loads` groups eight steps of a
short integer array scan before ANF inserts its loop poll. The body must
increase or decrease a local slot by one. The guard can include a checked
integer array read at that slot and local integer or boolean operations.
Each step evaluates the guard before advancing. The first false branch
or exception terminates the group without reading ahead. The loops
fixture checks partial groups, both directions and failure at the end.

# Local inlining and known callbacks

Before ANF lowering and ARC insertion, the compiler can inline saturated
calls to lexically known non-recursive curried functions. It uses definition
and call-site inline hints, a size heuristic for small direct-only helpers,
and specialization when a known closure can replace a call-only parameter.
A local call to a helper returning a float can also inline when the helper
escapes, including through a module export. A body of at most 24 Lambda
nodes is eligible. Arithmetic consumers can then use the unboxed result.
The same rule admits a single integer add, subtract, multiply, comparison
or bitwise AND, OR or XOR on two variables.
The inliner bounds expansion by depth and total copied Lambda nodes. A copy
gets fresh variable and static exit identifiers, and strict argument bindings
preserve evaluation order and side effects. Partial applications, unknown
callees, and functions marked `[@inline never]` keep ordinary calls.

For small integer recurrences, a single recursive binding can unfold one
level if every self-call occurs under a strict integer operation. Up to two
calls and 24 Lambda nodes are eligible. Each copy consumes the ordinary
unit budget. Tail recursion, effects and no-inline annotations disable the
rewrite. The remaining calls retain their polls and exception handling.

Release builds can specialize saturated calls to local functions before
inlining. A known callback must be used only at its full arity or passed
unchanged to another member of the recursive group. An integer argument
can specialize a parameter tested by a branch. The compiler copies just
the strongly connected group, shares copies across calls with the same
known arguments, and passes immutable captures as extra arguments.
Functions that access a mutable slot outside the copied group keep the
original call. A self-tail iterator that captures a local reference can lower to
a loop in the caller, where the ordinary reference pass can promote the
accumulator to a stack slot.[^lambda-clone]

The local reference and aggregate rewrites share Lambda escape analysis.
They follow immutable aliases and keep the allocation if an alias is used
directly or captured by a closure. Each rewrite defines which field operations
and branch tests it can replace.

Before lowering, the optimizer tracks reads of enclosing removable bindings.
It visits the right-hand side of an alias only when the body uses that binding.

The tterm codepoint replay uses this path to inline the iterator, its
callback, and the local dirty-span helpers in `State.handle_codepoints`.
`test/lambda_inline_test.ml` checks the direct loop and the absence of
closure allocations in a fixture with the same callback shape.

# Local functor applications

The Lambda inliner can expand a known, saturated functor application within
its existing size and expansion budget. Bindings for a functor's initialized
module fields stay visible to the compiler, so calls through a known
immutable module projection can name the specialized function directly.
Initializer effects still run in order for each application. The module
value and its fields remain available to first-class consumers, and functors
whose bodies are available only in a prebuilt archive use ordinary module
application.

# Cross-unit calls

The multi-unit build carries export summaries from compiled units to their
consumers. A summary follows a function through immutable Lambda block
allocations. It resolves the conservative field reads produced by signature
coercions when their owner is a known immutable block. Saturated calls
use the known entry and its ARC argument convention. Capturing entries borrow
a closure environment cached at module initialization. Small closed functions
over tagged scalar parameters can be expanded directly in the caller.
Pure direct calls and inlined leaf expressions preserve initialization
dependencies. Partial applications, dynamic targets, and prebuilt units
without summaries use ordinary closure application.

The summary carries suspension and immediate-result facts into ARC.
Non-suspending imports skip caller shadow roots. A suspending import keeps
the roots, and an over-application stays conservative because the returned
closure can suspend independently of the first call. The driver regression
exercises scalar inlining, signature slots, captured environments, partial
application, and suspension.

# Match lowering

Pattern compilation in translmod produces two shapes:

- **`Lswitch`** over the scrutinee with `sw_consts` (immediate ints /
  constant constructors) and `sw_blocks` (heap block tags) — when both are
  non-empty, `scrut & 1` discriminates immediates from heap pointers;
  block arms load the 16-bit constructor tag from `ArcHeader.tag` (`scrut -
  12`) and dispatch via a comparison chain, sharing a single `swfail` block
  when `sw_failaction` is present and merging arms with `phi` nodes. Any
  block with > 50 incoming `phi` edges is automatically split by
  `Qbe_il.optimize_blocks` into a trampoline tree so arbitrarily wide
  switches stay below QBE's `NPred = 63` parser cap without modifying
  vendored QBE. The same predecessor-to-block mapping assigns phi inputs
  and rewrites jumps to the split blocks.
- **`Lstaticcatch`/`Lstaticraise`** — static exits for or-patterns and
  wildcards. Raise sites record their predecessor block and argument
  values; the handler block emits one phi per binder merging all sites, and
  both the normal path and the handler merge into a join block (phi in
  tail position, copies otherwise). The matcher's tuple-let optimization
  (`assign_pat`) can also leave an `Lstaticraise` at the tail of a `Llet`
  chain used as a binding RHS; `Anf.conv_bind` lowers it as a terminator
  (bare `StaticRaise`, unreachable continuation dropped) exactly like
  `conv_expr` does in tail position — regression-tested in
  `test/anf_staticraise_test.ml`. Shared multi-constructor catch arms whose
  constructors have different payload arities (e.g. `Typedtree`'s
  `shallow_iter_pattern_desc`) also emit 0-occurrence `Llet(Alias, _, w,
  Pfield i param, ...)` wildcard bindings; `Anf.drop_unused_alias_lets` prunes
  zero-occurrence `Alias`/`StrictOpt` bindings before ANF lowering so higher
  field indices are never loaded out of bounds from smaller constructors
  (regression-tested in `test/anf_unused_alias_test.ml`).

# Native tail calls

Calls between functions can use a native tail jump when the arguments
fit in registers or, on ARM64 and AMD64 SysV or Apple, in the incoming
stack argument area.
Exact closure calls use the entry pointer directly, and remaining
application forms use a shared runtime dispatch path.
[Native tail calls and recursion elimination](/concepts/tail-calls.md)

# Embedded C emission

`occ compile-embedded` shares the OCaml frontend, ANF lowering, and ARC
pass with the QBE pipeline. It emits a C translation unit and an optional
header for one OCaml unit (with `--emit-cmi` / `--cmi-prefix` for
multi-module builds). The tagged-value ABI consumes owned arguments
and returns owned results. The backend covers direct functions, self-tail
recursive loops (`for (;;)` with bounded stack), 31-bit integer arithmetic,
bitwise, shift, comparison, and boolean primitives (with overflow-free C11
helpers and explicit trap on division or modulo by zero), branches, ADTs
and pattern matching (`Switch`, `StaticCatch`, `StaticRaise`, tagged blocks),
flash-resident `.rodata` constants (`OCAMLCC_EMBEDDED_CONST_PTR` with
immortal `0xffff` refcount for top-level constant records, variants, strings,
and arrays with zero arena allocations), cross-module calls and constant
getters resolved from imported `.cmi` signatures, mutable record fields,
`ref`s, mutable `array` / `bytes`, `for`/`while` loops, tagged `external` C
calls (borrowing arguments and returning owned values), and closures
(flash-resident `.rodata` thunks for non-capturing functions, arena-allocated
capturing closures, partial application, and over-application via
`ocamlcc_embedded_apply`). The backend emits one reusable forwarding
closure per local function or imported symbol used as a value. Embedded
bindgen registers declarations by emitted C name across the whole module
and emits each declaration after the types it references. Generated units
emit a compile-time
`_Static_assert` when required fields exceed `OCAMLCC_EMBEDDED_MAX_FIELDS`.
Embedded compilation respects the caller's `Build_mode.t`
(defaulting to `Release`). The SDK compiles and links the output with the
configurable static arena in `runtime/embedded` (`OCAMLCC_EMBEDDED_ARENA_SLOTS`
and `OCAMLCC_EMBEDDED_MAX_FIELDS`), which releases deep chains iteratively in
$O(1)$ stack space.
An owned field projection retains its heap result before the compiler
releases the parent. Immediate and borrowed projections read the slot
directly. The host sanitizer probe returns an inner pair through a
consuming projection and checks that only the pair remains live.
Integer literals must be in the signed 31-bit range, from −1,073,741,824
through 1,073,741,823. Arithmetic on tagged values wraps at that width.
The embedded runtime validates that every heap pointer falls within the
arena bounds and aligns to a block slot before dereferencing its refcount,
and verifies immortal `.rodata` pointers lie outside the arena with the
`OCAMLCC_EMBEDDED_REFS_IMMORTAL` sentinel.
Perceus in-place reuse (`DropReuse`, `AllocReuse`, `FreeReuse`) lowers to
`ocamlcc_embedded_drop_reuse`, `ocamlcc_embedded_alloc_reuse`, and
`ocamlcc_embedded_free_reuse`, reusing unique slots in place without
consuming additional arena capacity.
`occ bindgen --embedded` walks a typed `.mli` interface via `Embedded_bindgen`
to emit a typed C11 header and shim returning `ocamlcc_embedded_status`
(`OK`, `ERR_NULL`, `ERR_RANGE`, `ERR_CAPACITY`), validating 31-bit integer
bounds, opaque handle ownership (including atomic state transitions and
double-destroy guards), `char` (`uint8_t`), `string`/`bytes`
(`ocamlcc_embedded_bytes_view` / `ocamlcc_embedded_bytes_buf`), `int array`
(`ocamlcc_embedded_int_array_view` / `ocamlcc_embedded_int_array_buf`),
and arena slot headroom (`[@embedded.slots N]`)
without manual retain/release or heap allocation in user code.
The generator models ordinary returns and state-handle updates as distinct
call results. The same argument and result descriptions drive both the
header and the shim's validation and marshaling.
The emitter and shim generator use the same exported symbol encoder.
The embedded emitter shares argument assignment between static raises and
tail calls, evaluating all arguments before it updates any parameter.
[Stateful embedded library](/concepts/roadmap.md#stateful-embedded-library)

# Tail calls modulo constructors

`Frontend.compile_unit` runs OCaml's own `Tmc.rewrite` on the translated unit. A
`[@tail_mod_cons]` function gets a second version that receives the block and the
index to fill, so `List.map` and similar functions run as loops. An ambiguous
constructor is an error, as in stock OCaml. The initializing store lowers to an
unchecked `ArraySet`, which consumes the value and borrows the block, so ARC and
both backends need no new operation. An exception releases the partial result.

Functions without the attribute still use the C stack. `List.concat` recurses
once for each inner list and overflows where stock OCaml, with its 1 GiB stack
limit, does not. `tests/tail_mod_cons` compares million-element lists with stock.

# Self tail-calls

A self tail-call lowers to an explicit loop. QBE forbids jumps to a
function's start block, so `@start` jumps to a dedicated
`@loop` header whose **phi nodes** merge the formal parameters (from
`@start`) with the backedge arguments (one recorded site per tail call), and
the backedge is a plain `jmp @loop`. The existing loop lowering keeps
`sum_to 0 100000` in constant stack space.

**Mutual tail recursion** groups saturated tail calls between pure functions
or members of a general recursive closure group into one QBE function per
strongly connected component. Each internal tail call jumps directly to its
destination, whose phis receive just that member's arguments and closure
pointer when needed. The external entry and the closure wrappers still pass a
selector and use the existing padded argument convention. The direct edges
keep `even`/`odd` and `ocamllex` lexer DFAs in constant stack space.

**Captured recursive calls** share one dispatcher per strongly connected
component when all internal calls are saturated. Its arguments include a
member selector and slots sized to the largest member arity. A private
dispatcher can receive captures as ordinary arguments when the combined
arity fits. A first-class use in the enclosing body receives a wrapper of
the original arity that owns the shared dispatcher closure. The closure
dispatcher loads its environment at entry and borrows those values across
tail-call transitions. A self-tail call with a known tag jumps to its arm,
including its original finalizer poll and exception cleanup. Runtime
selectors use the shared entry switch. Dynamic sibling uses inside the group,
tupled functions, and captures of mutable Lambda slots use the general
closure path. `mutrec_closure_tail_test.ml` checks the private worker and
the escaping wrapper paths. The `cycle_collect` executable checks constant
stack use, escaping wrappers, partial applications and immediate reclamation.
[Closure capture and reuse audit](/concepts/perceus-arc.md#closure-capture-and-reuse-audit)

On the frozen tterm engine, QBE emitted 4 and 51 constant-tag jumps for
the two Parser dispatchers, 2 for State and 11 for State_sgr. Each kept
one jump to the shared entry. On the same 8,388,705-byte corpus, production
replay measured 40.938 and 40.825 MiB/s on `e0c5ec5` and 41.157 and 40.525
MiB/s on `184060e`. The ARM64 `__text` section grew by 13,408 bytes.

# Builtin resolution

When `--nostdlib` is off, `Stdlib` entry points surface in Lambda as field
loads from the `Stdlib` module block (`Lprim (Pfield (pos, _, _), [Lprim
(Pgetglobal id, [], _)], _)`). Instead of hardcoding slot offsets or
compiling throwaway probe snippets against the host switch's `Stdlib`,
`lib/builtins.ml` locates the active `stdlib.cmi` along `include_dirs`
(falling back to `Config.standard_library`), computes each entry point's
runtime slot index from the CMI signature, and matches the Lambda AST
without typechecking a probe. Builtin resolution, native C bindgen, and
embedded imports share the compiler-libs `Includemod.is_runtime_component`
predicate. Primitives and compile-time-only module aliases consume no slot.
See `test/builtins_test.ml` and `test/embedded_c_test.ml`.

Saturated calls to `Stdlib.Int.min` and `Stdlib.Int.max` use slots from the
selected standard library's `Stdlib__Int.cmi`. The driver passes the chosen
stdlib directory through even when it disables the host include path.
These calls become a signed comparison and selection of the original tagged
integer. The compiler follows immutable local aliases, including alias
chains, for saturated calls. Partial applications and first-class aliases
keep ordinary closure behavior. Project modules named `Int` and units
with a competing `Stdlib__Int.cmi` also keep ordinary application. See
`test/int_selection_test.ml` for the emitted IL checks.

## Captures rooted by a module

Tagged literal bindings propagate before Lambda inlining. For a function
reachable through the published module structure, references to immutable
module-initialization bindings can use private module slots. The initializer
transfers one owned value to each slot. Reads borrow that root and retain it
when transferring ownership. The slot preserves the identity of the value
created at initialization. Locals with per-invocation captures keep their
closure environments.

`Lambda_opt` identifies these slots before lifting mutually recursive
calls. Functions closed over module roots can use direct calls without
passing those roots as extra dispatcher arguments.

## Typed contract diagnostics

`Proof_check` lowers the typed implementation against its exported
signature. `ocpkg check` shares the typecheck. The frontend uses the
compiled interface selected by the build graph for both typing and
module layout. Looking only beside the implementation misses interfaces
in separate folders or with a differently capitalized initial on Linux.
That can expose a private helper in a public function's slot.
Builds reuse prepared
sources and staged interfaces, including on cache hits. The session
follows workspace helpers for capability bounds and loads package
contracts when a caller may need them.

`Proof_lower` resolves direct calls during typing. `Proof_ir` emits
precondition checks under the current path condition, followed by a
dependency on the callee. `Proof_check` verifies this dependency before
solving with the callee's guarantee. Each application gets a fresh result.
A cycle, missing body or failed check prevents reuse. A native assumption
propagates through dependent checks. Selecting one function limits the
report while keeping its dependencies available.[^verification-session]

An unannotated caller can have precondition checks in a nested structure
or an I/O loop. When the whole body cannot be modeled, the checker keeps
simple immutable arguments, primitive lengths and enclosing comparisons.
It quantifies over the remaining arguments. If this approximation cannot
establish the precondition, the report says `unsupported` and omits the
potentially unreachable witness.[^call-sites]

`Resource_analysis` recognizes the typed `fd < 0` test directly following
the native [Unix open](package-catalog.md#library-contracts) binding.
The error path owns no new descriptor. The other branch acquires an
owner that must be closed or transferred. At a branch join, every
returning path of an opener must provide an owned descriptor. An
exception path contributes no return value. A fallback scalar or
borrowed parameter fails the ownership check.[^descriptor-analysis]
`Proof_diagnostics` prints warnings or errors. `ocpkg prove` renders
all obligations, including those discharged successfully. See the
[verification policy](/concepts/roadmap.md#automatic-diagnostics).

[^verification-session]: `lib/proof_check.ml` handles ordered proof steps and conditional results.
[^call-sites]: `lib/proof_lower.ml` extracts direct applications and their enclosing guards.
[^descriptor-analysis]: `lib/resource_analysis.ml` separates the two outcomes of `arc_unix_openfile`.

## Small local calls after the inline budget

The Lambda inliner can expand a saturated, explicitly hinted local call
when the unit's general budget cannot cover it. An expanded body can include
other explicitly hinted local calls when the complete expansion fits the
existing 24-node fallback and call-depth bound. Oversized expansions and
explicit no-inline calls keep their ordinary entry points.

A small local wrapper whose arguments are projections, variables or tagged
literals can also forward directly to a known imported entry. The imported
call keeps its initialization dependency and exception behavior. Both
optimizations run before ARC ownership and finalizer poll insertion.

On the frozen 8,388,705-byte tterm replay, the ARM64 ASCII loop replaces
its row lookup and damage wrapper calls with an inline lookup and a direct
call to the damage unit. Its machine code went from 9,816 to 9,796 bytes.
Total native text grew by 3,984 bytes. Two paired production runs measured
37.73 to 38.41 MiB/s with 135.20 MB allocated per replay on both builds.

## Repeated local calls

Known local functions used only at saturated call sites can use up to 32
Lambda nodes at repeated sites. They still count against the unit's inline
budget. The small fallback for an exhausted budget and the repeated
callback limit remain at 24 nodes.

In the frozen tterm source, the new allowance inlined four `State.map_charset`
calls in `handle_codepoints`, leaving four direct `State_charset.map` calls.
The caller grew from 81,768 to 85,456 bytes and total native text from
3,995,004 to 4,056,788 bytes. The first timed pair measured 25.03 and 25.12
MiB/s. The second pair took 58.05 and 442.44 seconds of elapsed time for an
eight-second probe, so the timings do not isolate a throughput effect.

## Bounded leaves in exported metadata

Object and archive summaries have carried closed Lambda leaves since
version 6. Ordinary leaves have a 24-node budget. An explicitly hinted
leaf with a branch can use up to 50 nodes, including bindings introduced
by local helper inlining. The bounded format represents local variables,
tagged literals, conditionals, projections, and selected primitive operations.
Direct calls and calls through immutable aliases can use a leaf inside the Lambda
inliner's existing import budget. The caller then runs its usual bounds,
exception, finalizer and ownership passes on the copied expression.

A native module that re-exports a sealed closed leaf, for example with
`include Char`, publishes its own direct entry. The module block retains
the original closure, so physical equality and partial application still
work. The re-exporting module depends on the stamped initializer of the
original provider. A caller can then inline through the second module.

The caller initializes the provider through an implementation-stamped
symbol. It delegates to the same once-only initializer used by ordinary
calls. An older inlined object therefore requires the provider it was built
against. Older summary versions and malformed leaf payloads can still
supply direct-call facts.

The frozen tterm replay publishes a leaf for `Types.Csi_params.is_simple`.
Its recursive `group_end` and `State_damage.mark_span` use direct calls.
Native text grew from 3,985,696 to 3,995,004 bytes. The paired production
runs allocated 135.20 MB per replay on both builds. The baseline runs
ranged from 12.65 to 24.90 MiB/s, so the run cannot isolate a throughput
change from the inliner.

With tterm's guarded `State_damage.mark_row_dirty` source, the provider
publishes a leaf and the State unit keeps 18 direct calls, down from 40.
`State.handle_codepoints` accounts for 16 of those calls, down from 19.

## Callback templates

`List.iter`, `fold_left` and similar functions cost most when each element goes
through an indirect call. A sealed summary therefore also carries a `template=`
body for a curried function that calls one of its parameters, or passes one to
a function of its unit that does. The body is closed: private helpers are
copied with it, and exported siblings are read from the provider's block.
`Lambda_template` writes it with positions instead of names, up to 256 nodes and
8 KiB. A function that uses any other value of its unit, or a C function outside
`Ccalls`, has no template. `[@inline never]` and `[@inlined never]` are
respected, and debug builds do not use templates.

`Lambda_clone` copies a template when an argument is a known callback of at most
64 nodes, or a literal one of at most 192. It keeps the copy only if every known
callback ends up called directly, and otherwise emits the ordinary call. When a
function passes its callback to another function of the same `let rec`, as a
`[@tail_mod_cons]` entry does, everything it reaches there is copied together.
Templates have their own allowance, which also pays for each extra copy of a
callback. The copy refers to the provider's sealed
initializer, so linking it with a different implementation fails.

Folds and searches gain the most. `List.map` and `filter` still allocate and
release their cells. `Map.Make` operations are bound by allocation, not by the
comparison callback, and are not specialized. `test_callback_templates` compares
the stdlib iterators with stock OCaml and checks for leaks.

## Inlining imported aggregate producers

Units compiled together can share bounded Lambda bodies for functions that
return small immutable blocks. The copied code can include acyclic helper
functions with no module-local value captures. The caller keeps the provider's
initialization dependency. Lambda inlining runs before local aggregate
replacement, so a caller that only projects the result can receive the fields
at a static join without constructing the block. Persisted export summaries
continue to carry direct-entry facts.

# Native runtime measurements

The 2026-12-19 M4 Pro comparison used the same source and input data
for stock OCaml 5.5.0, the previous compiler at `684bb65` and the updated
compiler. Each of six executable orders occurred twice. Median CPU
time fell by 13.76–28.27% on the five broad workloads, which still
took 1.35–2.56 times stock CPU time. Four of five individual kernels
used less CPU than stock. See the measurement report for elapsed time,
peak RSS, compiler settings and raw samples.[^runtime-measures]

# Earlier performance experiments

At `b857e6a`, five interleaved tterm replay runs on Apple M4 Pro put median
Unicode event application at 467.17 ms per payload with ocamlcc and 39.20 ms
with stock OCaml 5.5.0. Total replay times were 570.00 ms and 57.79 ms. The
ocamlcc run used the default atomic runtime and matched all 1,758 parser
assertions from the stock build.

1. **Specialize known callbacks before ARC insertion.** Start with the
   iterator passed by tterm's `handle_codepoints` to `put_unicode_glyphs`.
   Specializing the callee for that iterator could turn indirect application
   inside the loop into a direct call and expose captures and local ref cells
   to scalar replacement. Measure Unicode apply time, closure allocations,
   and indirect calls together.
2. **Specialize bulk operations on proven `int array` values.** The
   [stdlib bulk operations](/concepts/stdlib-compatibility.md) use generic
   element access. Try checking slice bounds once and emitting direct stores
   for fill or an overlap-safe copy for blit. Compare plain replay and count
   generic setter calls.
3. **Small-object allocation and freeing.** The current
   [ARC allocator](/concepts/perceus-arc.md) uses per-thread magazines.
   Shared slab locks cover refill and return of groups of slots.

[^runtime-measures]: `docs/runtime-performance.md` links the samples from `tools/runtime-bench.py`.

[^design-doc]: Stage structure, goals, and the exception/fiber lowering
  plans are specified in `docs/design.md` §3–§4.

[^lib-pipeline]: The compile entry points and their output contract live in
  `lib/pipeline.mli`.

[^lambda-opt]: `lib/lambda_opt.mli` describes the facts returned alongside the optimized term.
[^bounds]: `test/bounds_test.ml` covers ascending and descending loops,
    wrapping addition and subtraction, and multi-byte access widths.
[^lambda-clone]: `test/lambda_clone_test.ml` covers self and mutual recursion,
    clone sharing, local reference promotion, and generic calls.
[^signed-division]: `lib/codegen_scalar.ml` lowers literal divisors. The differential test is wired as `test_integer_division`.
[^anf-scalar]: `lib/anf_scalar.mli` exposes one ANF-to-ANF transformation.
[^anf-sccp]: `test/anf_sccp_test.ml` covers effects, mutable loops,
    unreachable static raises, and source locations.
