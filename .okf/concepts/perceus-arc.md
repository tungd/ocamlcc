---
type: Concept
title: Perceus ARC and freestanding slab allocator
description: Static Perceus reference counting with reuse analysis, zero-leak error-return exceptions, weak references, and freestanding slab allocation.
tags: [arc, memory, allocator, perceus, phase-2]
status: stable
generated:
  by: antigravity/1
  at: 2027-01-03T01:40:00Z
sources:
  - id: design-doc
    resource: ../docs/design.md
    title: OCaml-QBE design document
  - id: arc-pass
    resource: ../lib/arc_pass.ml
    title: Static Perceus ARC and reuse pass
  - id: arc-analysis
    resource: ../lib/arc_analysis.ml
    title: ARC program facts and ownership analysis
  - id: arc-views
    resource: ../lib/arc_views.ml
    title: Local borrow and reuse transformations
  - id: arc-check
    resource: ../lib/arc_check.ml
    title: Ownership check of the pass output
  - id: arc-runtime
    resource: ../runtime/arc.c
    title: ARC ownership, reuse, exceptions and finalizer dispatch
  - id: slab-runtime
    resource: ../runtime/slab.c
    title: Size-class pages and magazines
  - id: runtime-words
    resource: ../../tests/runtime_words.smt2
    title: Source-based integer and slab checks
  - id: cycle-runtime
    resource: ../runtime/cycle.c
    title: Trial-deletion cycle collector
  - id: weak-runtime
    resource: ../runtime/weak.c
    title: Weak arrays and target registration
  - id: primitive-runtime
    resource: ../runtime/primitives.c
    title: Native standard-library and Bigarray primitives
---

# Perceus ARC & Freestanding Slab Allocator

Block teardown, cycle traversal, recursive dummy updates, and `Obj.dup`
share the word-child layout for closures, arrays, and ordinary scanned fields.
Shallow copies retain the source object's children. Resource-owning handles
are retained and shared.
`Obj.reachable_words` uses the collector's traversal for those values and
partial applications. It also follows the Bigarray backing object and skips
fiber internals.

Phase 2 replaces libc `malloc`/`free` with a freestanding slab allocator and static Perceus reference counting with zero-leak error-return exceptions and weak references.

## Runtime source layout

`arc.c` owns reference counting, reuse, exception slots, initialization and
finalizer dispatch. `slab.c`, `cycle.c`, `weak.c` and `primitives.c` own
allocation, collection, weak arrays and native primitives respectively.
They share implementation details through `arc_internal.h`. The public
`arc.h` layout and exported symbols are the same in the split build.
Fresh and reused objects share header initialization. Direct drops, reuse
claims, and child traversal use the same reference release operation. Weak
registration and reachability counting share a pointer set, and the
collector's trial map uses the same pointer hash.

Single-word numeric boxes use constant-size allocations in `slab.c`.
Fresh tag-zero pairs with two scanned words pass both owned fields to
`arc_alloc_pair`. The allocator initializes them without an extra retain.
Unscanned pairs, other tags and reuse tokens keep the general block path.
The subtree drop loop reads the scan count and weak-target hint together
for ordinary blocks with a spare scan bit. Oversized payloads and runtime
tags use their own layouts. `tests/stdlib_runtime.c` covers overflow
pages, aliased children, reuse, weak clearing and cycle-root counters.

In AddressSanitizer builds, destroying a suspended fiber clears the
redzones of its abandoned stack immediately before unmapping it. This
prevents a later allocation at the same address from inheriting a stack
frame's poison. On Linux, LeakSanitizer cannot follow global references
through the mapped slabs. The runtime registers the pointer word of each
live pthread handle and unregisters it on the last drop, before reuse.
On Debian ARM64, omitting both native destructors in a test link still
reported a leaked mutex and condition variable, 96 bytes in total.

## Freestanding Slab Allocator & Thread Safety (`runtime/slab.c`)

`ninja -j1 test_runtime_words` checks the length guards for byte strings
and arrays against a 68-bit calculation covering all 64-bit lengths.
It includes the 16-byte object header and the string terminator.
For each 32-bit total, Z3 checks the C implementation of `size_class_for`
using both lookup tables. Every index must be in bounds and the result
must be the first class with enough space, or `-1` when none fits.
The large-object path rounds up at 16 KiB, including the case where
the rounded size no longer fits in 32 bits. The same check proves that
the weak-target hint is stripped only below 32,768 payload words. It
checks the individual block contribution to `Obj.reachable_words` against
the payload plus a two-word header, rounded up after widening the byte
count. The fiber checks cover the required slot count and each growth
step of a shadow stack. They assume the existing stack is valid and
exclude the allocator and memory copy.[^runtime-words]

[^runtime-words]: `tests/runtime_words.py` translates selected C helpers for `tests/runtime_words.smt2`.

- **Size classes and slab reclamation.** The 12 classes span 16 to 2048 bytes across 16 round-robin thread arenas (`SLAB_ARENAS = 16` in the default runtime, `1` under `OCAMLCC_FREESTANDING`), with cache-line-aligned per-(arena, class) `SlabClass` locks protecting full/partial lists, per-slab freelists, and an `empty` slab cache (`SLAB_MAX_EMPTY_PER_CLASS = 8` on host, `2` freestanding) that keeps warm zero-slot slabs available across bursts without `mmap`/`munmap` churn and is returned to PAL by `slab_trim_empty_slabs()` on explicit `ocamlcc_arc_collect`/`caml_gc_full_major`. Slabs have size and alignment of 64 KiB; `pal_page_alloc_aligned` runs outside locks and excess retired empty slabs link intrusively through `SlabPage.next` for unmapping after unlocking. The `SlabPage` header starts at its base, so `slab_free` and cross-thread returns recover both `cls` and `arena` by masking the slot address. Allocations through 256 total bytes use a table indexed by the size rounded up to 16 bytes. Slots preserve 16-byte alignment.
- **Per-thread magazines.** Each thread stores 2,016 pointers in one
  array. Each pair of size classes gets half as many slots as the previous
  pair, from 512 slots per class down to 16. On ARM64 the cache now
  occupies 16,376 bytes, down from 49,304 at the same capacities.
  Refilling a magazine takes recycled slots first, then reserves a run of
  fresh slots with one bump-pointer update. A spill groups consecutive
  returns to the same page and updates its occupancy once. A page whose
  occupancy reaches zero needs no free-list writes.
  Cached slots pin their pages, including across threads, and do not count
  as live objects or allocated words. The thread destructor returns cached
  slots to the owning arenas and merges the counters. The shared allocator
  handles threads without a cache and late destructor calls.[^slab-runtime]
- **Unified inline atomic ARC (`atincw` / `atdecw`) & unique-owner release.** Desktop and POSIX builds use a single thread-safe default runtime (`libocamlrt.a`); the legacy `--single-thread-rc` / `--inline-single-thread-rc` / `libocamlrt_st.a` profile was removed (`ef032af`). Mortal heap retains emit QBE `atincw` directly on `&hdr->refcount`. Eligible releases emit `atdecw` (checking whether the prior refcount was `1`) and branch to a cold `ocamlcc_release_dead()` helper only on final release—for objects already `CC_BUFFERED`, or non-cycle leaves (`ARC_TAG_STRING`, `ARC_TAG_FLOAT`, `ARC_TAG_FLOAT_ARRAY`, `ARC_TAG_CUSTOM`)—while first-time cycle-candidate registration and error/raise cold paths (`compact_arc`) call runtime helpers (`arc_release` / `arc_release_val`). In C runtime teardown (`release_reference`), `hdr->refcount` is loaded with `memory_order_acquire`, unique non-weak owners (`rc == 1 && !might_be_weak_target(hdr)`) bypass the atomic decrement RMW (`refcount_drop_last` also drops the redundant trailing acquire fence). Automatic finalizer and async-signal polling coalesces into a single `_Atomic uint64_t ocamlcc_poll_pending` word (bit `0` signal flag, `2` per active finalizer), while `Arc_pass.emit_shadowed_call` elides `Finalizer_raise` post-call `CheckExn` checks on pure non-faulting tail continuations whose callers already check `ocamlcc_automatic_finalizer_raised`.
- **Freestanding / embedded single-thread paths (`OCAMLCC_FREESTANDING`, `runtime/embedded/`).** Non-TLS single-thread optimizations in `runtime/` (relaxed refcount stores, lock-free 1-arena slab/CC shard paths, process-owned `single_magazines`, and static `ocamlcc_exn_slot` / `FiberThreadState`) are gated solely on `-DOCAMLCC_FREESTANDING` for libc-free freestanding targets (`test_freestanding_linux`), alongside `runtime/embedded/` for MCU firmware.
- **Atomic refcounts & counters**: `ArcHeader.refcount` is `_Atomic uint32_t`, updated via C11 `<stdatomic.h>` or QBE inline `atincw`/`atdecw` (`arc_retain`, `arc_release`, `ocamlcc_release_dead`, `arc_drop_reuse`, `drop_child_val`, `arc_alloc_array`, plus CAS-based `arc_try_retain` for weak-ref upgrades); `g_next_oo_id` is `_Atomic int64_t`. In the default threaded runtime, `live_objects`, `live_bytes`, `alloc_words`, and `reuse_hits` are stored in per-thread `SlabThreadCache` slots updated via single-writer relaxed loads/stores (zero atomic RMWs on alloc/free), folded into the globals on thread exit, and summed under `g_thread_cache_lock` by `arc_counter_snapshot()`.
- **Large blocks**: allocations `> 2048` bytes round up to `16 KB` page alignment and release directly via `pal_page_free`.
- **Leaf retirement.** Unmarked strings, boxed floats, and flat float
  arrays can go straight to allocator return on their last release.
  Weak targets, reuse tokens, and objects with custom destruction use
  the full retirement path. The native test covers weak boxed floats,
  slab strings, page-backed strings, and reuse at every size-class limit.
  In five paired tterm trials, default Unicode replay went from 144.53
  to 137.36 ms per payload and single-thread Unicode from 120.69 to 114.63.
- **O(1)-stack tail drop**: `release_subtree` tail-iterates on the last dying child (`tail`) and uses a `256`-entry stack buffer plus lazy `pal_page_alloc` overflow pages (`DropPage`) for deep non-tail trees. The first drop registers a candidate before `atomic_fetch_sub` when `rc > 1`, preventing any race with a concurrent final drop.

With `OCAMLCC_FREESTANDING`, one static `single_magazines` array per size class runs without pthread TLS or allocator locking; a full process-owned magazine returns its older half in one batch so old cached slots age out as frees continue. Raw `ocamlcc_arc_collect`, `Gc.full_major`, and `Gc.compact` drain the calling thread's magazines. Returned slots can release otherwise empty slabs. On desktop/POSIX targets, threads own their own `SlabThreadCache` magazines and drain them at collection points or thread exit.[^slab-runtime]

## Middle-End ARC Pass

`Arc_analysis.Program_facts` computes direct-call, suspension, exception,
immediacy and export information for a program.[^arc-analysis]
`Arc_views` rewrites local borrowed projections and snapshots and carries
reuse tokens through continuations.[^arc-views] `Arc_pass` owns the lexical
ownership scope and exception frame used to emit retain, release and unwind
nodes. Static handler labels are scoped to the body of their catch. Leaving
an inner catch restores the outer label's ownership facts.

Object and archive summaries already carried a suspension boolean in
version 6. Version 7 identifies proofs produced with the conservative
analysis. A caller can elide roots or use the borrowed entry when a
matching summary proves the function cannot suspend. Older boolean rows
keep the owning direct entry and its exception convention,
including when a newer compiler repackages them. Calls through unknown
closures, native C entries without a suspension proof, and effect operations
that may suspend keep their roots.

In the tterm replay built with `184060e`, `Rows.clear_sparse` and
`Rows.clear_cells` prove they cannot suspend. The ASCII path still reaches
`List.find_all` through scrollback retention and release.
`State.handle_codepoints` calls `State_text.classify`, and the CSI and
terminal bytes paths still reach generic closure application.

- **Ownership**: `Let`-bindings and function parameters start owned (`+1` rc); `Pure` global functions and static literals/immediates omit refcount traffic; closure captures (`env`), self-refs, and `LetJoin`/`While`/`For` outer references are **borrowed** (with `frame_borrowed` distinguished so exceptional unwinding cleans them up cleanly).
- **Pure-defs analysis** (`Anf.pure_defs`, shared by `arc_pass` and `codegen`): a function (or whole mutual `let rec` group) whose free variables are only its own parameters plus already-collected pure functions is an immortal static function — its binding gets no refcount traffic (no `Release`, no `DropReuse`), and codegen defines it with `has_closure = false` and groups mutual tail calls into trampoline SCCs. The analysis recurses into function bodies and every branch/join region (`LetJoin` rhs, `If`, `Switch`, `TryWith`, `While`, `For`, `StaticCatch`), so non-capturing helpers nested inside other functions are static too; a spine-only walk used to own+release them, forcing codegen to synthesize an immortal `clos.N` wrapper purely to feed `arc_release_val`. Regression-tested in `test/pure_nested_test.ml` (fronted through `Frontend.compile_implementation`, asserting non-capturing funs are never `Release`d).
- **Output check.** With `OCC_VALIDATE_ARC=1`, `Arc_check` walks every path of the pass's output and rejects leaks, double releases, reads after release, disagreeing joins and missing shadow entries.[^arc-check] `Anf.discard_result` drops the result of a loop body where it is produced, since OCaml accepts bodies of any type.
- **Borrowed OCaml parameters.** Static functions can use an alternate entry for read-only pointer arguments. The ARC pass follows saturated forwarding to other borrowed parameters and solves recursive groups to a fixed point. Direct callers can select the worker when they already keep the arguments live. The owning entry handles closure calls and imports without a borrowed entry. Mixed calls transfer arguments in the owning positions. Unknown and potentially suspending calls keep the conservative convention.
- **Owned projections during rebuilding.** A call followed by a reusable allocation can take ownership of a projected field when its parent would otherwise die at the call. This lets the parent release its children before recursive traversal and preserves reuse of unique list cells.
- **Nested bindings in borrowed workers.** A nested closure disqualifies the parameters it captures. A recursive group applies the same rule to every member. A worker and its owning entry share nested static symbols. The Lambda inliner substitutes already-evaluated variable arguments with a generic representation to avoid introducing extra owners in the inlined body.
- **Field and array ownership.** Lambda's immediate field stores lower to a single store. Overwriting a pointer-capable field or array moves the old value out before publishing the new value and releases the old owner on the heap path. Pointer-capable reads test the loaded value before retaining. Generic arrays still dispatch on the runtime layout, and checked stores release a rejected pointer-capable argument on the exception path.
- **Codegen heap proofs.** Fresh block, array, closure, and boxed numeric allocations produce non-null heap values. Copies and joins keep that fact when all inputs are known heap values. Checked byte and array allocations establish it only after the success check. A field or indexed access also establishes that its SSA receiver is heap on the dominated continuation. A dereference of a stack slot also proves later loads from that slot until an assignment, a join, or a loop backedge invalidates the fact. ARC calls on proven heap values need no guard. Unknown values use an unsigned check on the isolated low bit, which is zero for the native FFI null sentinel, one for immediates, and greater than one for heap pointers. `For` loops use the raw induction variable for indexing and polling, and tag it on demand for ordinary OCaml uses or closure captures.

- **Local immutable aggregates.** The Lambda pass replaces an immutable block of one to four fields with its component bindings when all uses project fields or inspect the known constructor. Strict bindings expose the final allocation under inlined argument bindings and sequences. Conditional and match expressions with a common constructor and field count pass their components through a static join. Tuple, option, and result payloads still evaluate once, even when unused. Escaping values and closure captures retain the aggregate and its ordinary ownership.
- **Local field borrows.** ARC can fuse an immutable pointer projection into a local access or load it once as a borrowed view when a loop reads it. Liveness keeps the receiver through the last view use and protects it across intervening calls and unwinds. Branches inside the loop can read the view. The view analysis also checks mutable-slot snapshots, tracking overwrites along each path and across loop iterations. The loop condition on field borrowing preserves early receiver retirement and constructor reuse in ordinary matches. A mutable projection can fuse with a single reader across local field reads, index arithmetic, and conditional joins. A constructor test can also lead to a borrowed payload read in one of its branches. Calls and writes keep the original snapshot and its ownership. Small local functions with explicit inline hints and no nested applications can still expand after the general inlining budget is spent.
- **Field & mutation balance**: Field reads with Lambda’s `Immediate` kind and `Pintarray` reads produce tagged immediates, so codegen omits the retain and ARC treats the result as unmanaged. Other pointer-capable field and array reads retain their results. `test/immediate_access_test.ml` checks both paths. `SetField`/`ArraySet`/`Assign` release overwritten values; a `MutLet` slot is released exactly once, where it leaves scope (function-exit `Halt`, `Raise`, or `StaticRaise` to a narrower handler).
- **C-call ABI registry.** `lib/ccalls.ml` records the external arity, exception and suspension effects, and whether the return value is immediate. `Anf` uses the registry when lowering known primitives. ARC uses the effects for exception cleanup and the Fiber shadow stack. Directly lowered builtins can also declare an immediate result. `test/ccalls_test.ml` checks the registry.
- **Comparison contract** (`val_compare_raw` in `runtime/primitives.c`): structural comparison is bounded — a C-recursion depth limit (10 000) plus a shared step budget (10⁸) raise `Invalid_argument "compare: cyclic structure"` instead of smashing the stack on cyclic records (even under ASan `-O1` stack-frame instrumentation) or spinning forever on tail-cyclic lists. Unscanned leaf blocks (`ARC_TAG_FLOAT`, `ARC_TAG_FLOAT_ARRAY`, `ARC_TAG_CUSTOM`) compare by numeric/element value and are excluded from `is_cycle_candidate_obj`, `release_subtree` child walks, and `cc_visit_children` via `is_unscanned_leaf_tag`. Float/custom unary and binary ops return owned `rc=1` boxes (`is_imm_binop` / `is_imm_unop`), `FloatField` returns a fresh `rc=1` box, `SetFloatField` borrows the source float, and `Pfloatarray`/`Pgenarray` array construction/mutation release consumed `ARC_TAG_FLOAT` inputs after copying their unboxed `double` payloads. Exception-constructor id blocks (tag 248: field 0 = name string, field 1 = OID) compare **structurally** (name string, then OID) like real OCaml, deterministically, instead of by raw heap address. `pipe`/`fd_read`/`fd_write` raise on failure (`Sys_error "pipe failed"` / `Invalid_argument "index out of bounds"` on out-of-bounds reads/writes) instead of `pal_abort`, and are registered `raises = true` in the C-call ABI registry so `TryWith` unwinds correctly; OS errors on read/write still return the negative count for the Fiber I/O machinery to poll.
- **Immediate static joins and local slots.** A static handler argument needs ARC only when an incoming exit can pass a managed value. The pass intersects those facts per binder, follows local definitions and nested exits, and uses the handler facts when inferring the result of a catch or join. A local mutable slot uses the immediate convention when its initializer and every assignment are proven unmanaged and no closure captures the slot. That removes retains on reads, releases on writes or scope exit, and fiber shadow roots for that slot. A possible heap write keeps the owning slot path. `test/arc_immediates_test.ml` checks the emitted roots for immediate and mixed paths.
- **Generated ARC guards.** QBE uses the same nullable heap test for explicit retain and release operations, field and array accesses, and owning-slot cleanup. The heap path emits inline `atincw`/`atdecw` + `ocamlcc_release_dead()` for leaf/buffered updates and calls `arc_release` when cycle registration may be needed; compact exception cleanup (`compact_arc`) and C entry points use `arc_retain_val` / `arc_release_val`.
- **Mutable-slot scope invariant**: For owning slots, `Halt`s that flow into a `LetJoin` rhs, `While`/`For` condition/body, or a loop-exit continuation are *not* scope exits, so they must not emit `ReleaseMut` for slots that remain in scope. `env.scope.no_release_muts` (set to `env.scope.muts` when descending into those regions) defers such slots to the continuation that still uses them; `Halt` releases `env.scope.muts - env.scope.no_release_muts`. Muts introduced *inside* the region still release at its own `Halt`. Regression-tested at the middle-end level in `test/arc_mutlet_test.ml` (drives hand-written `Lmutlet` Lambda terms through `Anf.of_lambda` + `Arc_pass.run` and counts `ReleaseMut` per slot).
- **Native C externals.** User declarations use the compiler-libs native
  symbol and argument and result representations. QBE assigns registers and
  stack slots according to the target C ABI. Unboxed floats cross as C
  `double`, unboxed int32 as a 32-bit word, and unboxed int64, nativeint, and
  untagged OCaml int as 64-bit words on the supported targets. ARC keeps boxed
  argument owners live through the call. A potentially raising call checks
  the exception slot before boxing its numeric result. `[@@noalloc]` skips
  that check under the allocation and exception contract.
- **Native C suspension.** An external declaration may use
  `[@@ocamlcc.nosuspend]` for a C entry point that cannot switch Fibers or
  invoke code that can suspend. The promise follows the native symbol in
  typed declarations and imported interfaces. Registered runtime entries
  keep their own suspension facts. Other native calls keep conservative
  roots, including calls marked only `[@@noalloc]`. The native fixture
  switches Fibers through a C call that neither allocates OCaml values nor
  raises and checks that abandoning the Fiber releases its live value.

- **Internal closure application.** Generated OCaml calls use the raw apply helpers inside the OS-thread mutator boundary. Exact arities one through four dispatch directly with register arguments. Partial, over-, and larger applications use the generic dispatcher. The fixed C signatures and dispatch cases derive from the same argument lists through arity 32. The C host apply API, generated FFI shims, standalone main, and exported unit initializers establish the mutator boundary.
- **Application shadowing.** A known partial application constructs a PAP and executes no callee body. A known over-application can use the fixed-point suspension analysis for its first saturated call. If that call can suspend, the pending arguments are shadowed before entry and popped on return or exception. The returned closure transfers into generic application. Each callee roots the owners it needs across suspension. The runtime protects pending arguments during generic over-application. [Closure ownership in tail calls](/concepts/tail-calls.md#ownership-and-control-flow) The codegen regression covers both first-call effects and the dynamic second call. The native `oapp=` probe in `examples/fiber_test.ml` checks weak reachability and zero leaked ARC objects when the first call suspends and is abandoned.
- **Local ref promotion.** After Lambda inlining and flattening of strict right-hand sides, the compiler can replace a one-field mutable block with a stack slot. All uses must be field-0 reads, writes, or integer updates, including through immutable aliases. A closure capture or other use of the block address keeps the heap representation. Immediate slots bypass ARC and shadow roots. Pointer-capable slots retain their normal ownership and unwind cleanup. `test/local_refs_test.ml` exercises both lowered representations.
- **In-place reuse.** `DropReuse` pairs dead unique heap blocks with downstream `AllocReuse`. Independent tokens can reach different constructors in the same branch, and a claimed constructor can also accept a fallback token. The runtime selects a matching slab size class and frees the unused token. Each outstanding token is shadowed across suspending calls and freed on unmatched branches and exceptional exits. This allows the two-cell unroll in upstream `List.map` to reuse the complete unique spine. Shared spines remain readable and map builds new cells for them.

### Immutable field transfer

When a function takes all fields in a prefix of an immutable record
exactly once and immediately drops its owner, the native backend can
combine those operations. It accepts ascending or descending loads
with no intervening operation. `arc_take_fields` transfers the selected
references out of a unique, ordinary scanned block without weak upgrades.
It releases any remaining pointer fields through the usual worklist.
If the caller requested a reuse token, it can keep the retired storage.
Shared objects, weak targets and other layouts retain the selected
fields before dropping the parent. Aliased fields still supply one
reference per selected slot.[^arc-runtime]

### Borrowing during recursive tree walks

`Arc_analysis.Descent` checks that every full recursive call takes the
next node from an immutable field of the corresponding parameter. A
choice between two children can branch to two tail calls while evaluating
the condition once. Mutable edges, partial applications, escaping recursive
closures and calls with an unrelated next node keep their ordinary
ownership behavior.[^arc-analysis]

On the native backend, an update that already needs its parent after
every call can use a private worker directly. For a traversal of different
children, a sharing test selects the worker on shared roots. The unique
case can still release nodes early or reuse their storage. The test
is a performance hint. Even if another thread releases the last alias,
the entry keeps its own reference. It also owns the closure captures and
can lend a callback passed unchanged across recursion. If a call suspends,
the owning frame protects these values on the fiber shadow stack. A
returned child gets its own reference. The embedded C backend keeps
its existing tail loops.[^arc-pass]

## Closure capture and reuse audit

ANF computes free variables with lexical binders removed. ARC retains
only these captures at allocation, and code generation reads matching
environment slots. For a statically known immutable block, a closure
that reads one field captures that value instead of the block. Unused
sibling fields can die before the closure does.

Lambda splits recursive definitions into dependency-ordered components
before deciding whether to share a dispatcher. Independent groups do
not inherit each other's captured environments. Private dispatchers
called only at full arity can use ordinary ARC-owned capture parameters
when the arguments fit. ARC can release a capture once a path no longer
uses or forwards it. A first-class wrapper keeps its callable
environment for future invocations, including captures that a later
member may read. A group that passes its own functions as values can
still require cyclic ARC closures.

For local loops whose callbacks do not escape, the known-callback
cloner can remove the closure and expose local references to scalar
promotion. Otherwise ARC borrows captured values from the live closure.
Holding that owner across a rebuilding call can inhibit unique-cell
reuse, so field fusion retains the consuming projection when it can
free the parent before the call.

## Zero-Leak Exceptions, Cycle Collection & Weak Clearing
- **Zero-leak exceptions & `in_tail` tracking**: The exception slot carries raised values and is swapped per fiber by `fiber_swap_to`; `CheckExn`/`Unwind` execute local frame cleanup before branching to enclosing `TryWith` handlers or returning `1` to callers. `Arc_pass` tracks `env.exn.in_tail` (`false` inside `LetJoin` rhs, `TryWith` body, and `While`/`For` loops) so `is_pure_tail` never suppresses `CheckExn` or shadow push/pop on a `Halt` that flows into a downstream join point or loop continuation (regression-tested in `test/arc_checkexn_join_test.ml`). The raising analysis treats unknown and over-applied calls, yielding `Ccall`s, `Weak` `Ccall`s, structural/total-order comparison `Ccall`s (`caml_equal`/`caml_notequal`/`caml_compare`/`caml_lessthan`/`caml_lessequal`/`caml_greaterthan`/`caml_greaterequal`, which raise `Invalid_argument` on cyclic structures or functional values), `Binop ((Div | Mod), _, _)`, safe indexing (`StringGet`/`BytesSet`/`ArrayGet`/`ArraySet` with `safe = true`), `CreateBytes`, and `MakeArrayInit` as potentially raising so enclosing `TryWith` handlers retain live values, `CheckExn` unwinds frame values/reuse tokens, and `arc_alloc_bytes`/`arc_alloc_array`/`ocamlcc_weak_*` raise `Invalid_argument` (releasing consumed `init` on invalid array length) instead of aborting. `TryWith` preserves `env.scope.frame_borrowed` alongside `catch_owned` in `try_owned` so raising inside joined expressions keeps borrowed references alive across handler and continuation execution.
- **Exception checks on the slow path.** A failed inline bounds check raises and enters the same ARC cleanup as a checked call. Success continues directly after the access. A fixed-point analysis follows saturated local calls and imported raising facts. Unknown calls and automatic finalizer callbacks remain potentially raising.
- **Literal integer divisors.** Tagged and boxed division and remainder
  by a nonzero literal have no division exception edge. A zero or dynamic
  divisor keeps its check and associated unwind. Automatic finalizer
  callbacks keep their own exception checks.[^arc-analysis]
- **Fixed-length array indexing.** Bounds analysis follows immutable
  Lambda bindings created by a literal array or the selected Stdlib's
  `Array.init` with a constant nonnegative length. Captured arrays carry
  their length into local functions. Branch and loop inequalities can
  prove both nonnegative index and an upper bound on the entire access.
  A proven unchecked access removes the corresponding exception edge.
  The earlier fixed-length optimization left the tterm `Types.simple`
  export with only the automatic finalizer exception effect. For that change,
  tterm replay medians increased by 0.04% to 0.52% in five paired trials.
- **Empty exception checks.** Default ARC keeps the exception value per
  OS thread and publishes a count of active slots. Generated checks skip
  the TLS call while the count is zero. A nonzero count still requires
  checking the calling thread's slot. Replacement preserves the count and
  thread exit clears a pending count. `OCAMLCC_FREESTANDING` stores the slot
  in a process global. (Historical paired tterm trials kept here reported
  both the default runtime and the now-removed desktop `--single-thread-rc`
  profile.)
- **Compact exception cleanup.** Error branches, failed checked stores, and
  release chains ending in a raise use `arc_release_val` runtime calls for
  cleanup (`compact_arc`), while the normal continuation emits inline
  `atincw`/`atdecw` reference counts.
- **Recursive closures**: the [compiler pipeline](/concepts/compiler-pipeline.md) gives saturated recursive calls one shared dispatcher closure. Its environment owns the captures once, and optional wrappers for first-class uses in the enclosing body own that dispatcher independently. Direct tail transitions borrow the captures. The collector still covers cyclic structures and recursive groups that use sibling closures as values.
- **Cycle collection.** `ocamlcc_arc_collect` performs Bacon–Rajan trial
  deletion. The collector uses a separate `TrialMap` so trial decrements
  leave live reference counts intact. It takes `g_cc_collect_lock`, excludes
  competing mutators, then takes the finalizer registry lock (`g_cc_lock`)
  and the root shards in ascending order. It releases the shard and registry
  locks before dropping outgoing edges or returning dead objects to slabs.
- **Foreign calls.** Generated C bindings cover initialization, retain and
  release, argument and result conversion and exception cleanup with
  `arc_mutator_enter` and `arc_mutator_leave`. The `ocamlcc_apply*` functions
  enter the same gate. Fiber switches and partial applications run inside
  the calling thread's gate. An external collector waits for active
  mutators. A collector inside a mutator skips a conflicting trial to avoid
  deadlock. Hosts that manipulate raw candidate pointers concurrently
  with collection must use the gate around graph changes and releases.
- **Fiber roots.** The collector follows shadow-stack slots, the entry
  closure, the resume and suspend payloads and the exception slots of each
  [fiber](/concepts/wren-fibers.md#owned-values-and-stack-teardown).
  This lets a cycle through a suspended stack die. The scheduler keeps an
  owning reference to a queued fiber. See `test_fiber_shadow_cycle` in
  `examples/cycle_collect.ml`, `test_fiber_handler_ownership` in
  `tests/stdlib_runtime.c` and the concurrent trial in `tests/mt_ffi_host.c`.
- **Module-init slots & re-entrancy**: each compilation unit owns an `ocamlcc_global_<Mod>` slot (`0` = uninitialized, `-2` = claimed by an in-flight init, any other value = published module value). `ocamlcc_init_try_enter` CASes `0 → -2` and returns `1` to run the initializer; a `_Thread_local` active-slot stack (`tls_init_slots`, depth ≤ `OCAMLC_INIT_MAX_DEPTH = 64`) makes same-thread re-entrancy return `0` instead of spinning — mutually dependent units (`.mli`-mediated, e.g. `mut_a`/`mut_b` in `test/driver_test.ml`) recurse into each other's `ocamlcc_init_<Mod>` while the outer initializer is still running, and without this the inner call would spin forever on its own `-2` claim. A slot marked `-2` by a *different* thread is still spun on until published. `ocamlcc_init_finish` publishes the initializer result (or `0` when `ocamlcc_get_exn()` holds a raised exception, so a later initialization attempt can retry) and pops the thread-local claim.
- **Channel I/O buffers & Bigarray raw path**: `CamlinternalChannel` (`stdlib/camlinternalChannel.ml`) implements 4096-byte buffered `in_channel` and `out_channel` over raw POSIX fd wrappers (`ocamlcc_raw_fd_{read,write,lseek,size,close,isatty}` validating `Bytes` slices against `ArcHeader.reserved`, plus `ocamlcc_stdio_flush`). `CamlinternalChannel.unsafe_input_bigarray` / `unsafe_output_bigarray` transfer chunks through `ocamlcc_ba_of_bytes_slice` / `ocamlcc_ba_to_bytes` in `runtime/bigarray.inc`, which validate the Bigarray extent with `ba_channel_range` and slice the `Bytes` buffer against its `ArcHeader.reserved` rather than probing `(ArcHeader *)a->data - 1` (since `ArcBigarray.data` is a raw PAL page or foreign C pointer with no `ArcHeader`). Regression-tested in `tests/stdlib_runtime.c` (`test_bigarray_channel_io`) and `tests/stdlib/channels/`.
- **Weak arrays (`ARC_TAG_WEAK = 249`).** Weak registrations mark small heap targets before the weak slot can be observed. Both ARC retirement and cycle collection skip the weak lock and target hash for an unmarked small object. The hint uses the spare high bit of the atomic scan-count field, preserving the 16-byte header. The runtime reads the logical count with `arc_scan_count`. Large objects retain their full count and the existing weak-table check. Reuse clears the hint, shallow copying keeps each object's own hint, and dummy updates preserve an existing registration. Last finalizers and ordinary weak slots share registration; weak blits copy already-registered targets. Locked clearing still removes every matching slot before freeing the storage. Concurrent weak upgrades take an owned reference only while the target is alive.

### Cycle-root registration on drops

For objects in a 64 KiB slab, one bit in a 512-byte bitmap identifies
each possible 16-byte header position. The first registration on a page
after a trial links the page into its arena's shard under the shard lock.
Other registrations and removals use atomic operations on the bitmap.
Multiple threads may mark the same slot or neighboring bits. Each registrar
holds its reference until it has marked the slot and set `CC_BUFFERED` in
the atomic header. The last drop observes the marks and clears the slot
before reuse. Empty pages unlink before reset or unmapping. Page return
can take a shard lock under a size-class lock. The trial never takes
these locks in the reverse order.[^slab-runtime]

The hosted runtime uses one shard per arena (16 in total). Freestanding
builds use one. Separately mapped objects still use a locked vector with a
header index in a shard selected by pointer hash. During a trial the
collector drains each queued page into the corresponding vector, iterating
only set bits within nonempty words. It clears each candidate's buffered
flag before admitting other mutators. A reachable cycle through an immutable
record may become unreachable later, so a subsequent shared drop must
register that record again.[^cycle-runtime]

Only candidates use the buffered flag. Strings store lengths and custom
objects store kinds in the same header word. `caml_update_dummy` unregisters
an old candidate before changing its shape and resets the word when
switching back to an ordinary record. The native tests cover retagging,
slot reuse, mixed page sizes and successive trials. `tests/cc_reserved_race.c`
exercises concurrent marking and clearing, duplicate drops and moved
large-object indices under ThreadSanitizer.

In a freestanding build a shared drop can skip registration if a small
block currently contains only immediates. A later drop checks again.
Both variants can retire such a block directly on the last drop when it
has no buffered root or weak registration, including for reuse.

An instrumented single-thread run built lists of 1, 16, 128 and 4,096
integer pairs. Eight shared drops per cons cell produced one root insertion
per cons and one removal when the list died. The pairs produced zero
insertions. A separate OCaml oracle built a self-referential int-pair list.
Dropping it left two live objects, which an explicit collection reclaimed.
Cycle eligibility therefore depends on the graph through the tail.

### Trial table sizing

The collector reserves space for the buffered roots before the trial. The
table capacity stays a power of two while its backing allocation rounds to
pages. Lookups and rehashing use the same mask, and the table still grows as
traversal discovers additional objects. In 33 paired single-thread samples
per build on macOS ARM64, collecting a 32,768-node ring went from a median of
4.698 ms to 2.877 ms. Releasing an acyclic chain of the same size went from
0.278 ms to 0.272 ms. Each sample reclaimed the ring and returned to the
original ARC live count. These measurements cover the synthetic graphs.
Hosted collection can also wait for active mutators and do finalizer
discovery. The table change affects the trial itself.[^cycle-runtime]

The collector also retains its `TrialMap`, sharded root vectors (capped at 128 KiB per shard across 16 hosted shards, 2 MiB total), and four
`CCVec` scratch buffers across collections (capped at 4 MiB each, with oversized mappings detached
before unlocking `g_cc_collect_lock` so `munmap` runs outside the pause).
The scan, black, dead, and outgoing-edge buffers use the same reset and
detach path. Finalizers from the cycle trial and cleared weak targets share
the list partition that claims ready registrations in order.
A 32-bit generation counter (`gen`) in `TrialEntry`'s existing padding resets
the table in $O(1)$ without per-collection `mmap`, `munmap`, or `memset`.
On macOS ARM64 (`cc_bench`), 100-iteration 1,024-node ring pauses dropped
from 0.070/0.079/0.084 ms (p50/p95/p99) to 0.045/0.048/0.054 ms under atomic
RC and from 0.050/0.059/0.134 ms to 0.042/0.046/0.073 ms under single-thread
RC; 33-iteration 32,768-node ring p95/p99 dropped from 2.690/2.785 ms to
2.416/2.520 ms (atomic) and from 2.520/2.537 ms to 1.991/2.088 ms (single-thread).

**Weak copies.** A shallow duplicate starts with its own weak-target state.
`Weak.get_copy` uses the same copy path as `Obj.dup` and preserves the logical
layout while taking ownership of copied pointer fields. Runtime-managed
objects such as fibers and unsplittable custom handles retain their existing
alias behavior.

# Ownership of atomic field values

A load acquires its owned reference while replacement of that slot is excluded. Exchanges transfer slot ownership to their caller, and successful compare-and-set releases the displaced reference after unlocking.

## Mutable memory shared by threads

Without a lock, a thread can load a pointer from a mutable field, lose the
CPU to a thread that replaces and frees the value, then retain freed memory.
OCaml programs with data races must stay memory safe, so plain mutable
fields, arrays, `Atomic`, lazy values and the polymorphic primitives all
follow the rule above.

`ocamlcc_threads_started` selects the path. An executable clears it at
startup, and `Domain.spawn` or `Thread.create` sets it for good. While it is
zero, generated code uses plain loads and stores after one predicted branch.
Once it is set, a pointer load takes one of 256 spinlocks chosen by slot
address, retains the value and unlocks. Replacement takes the same lock and
releases the old value after unlocking, so destruction stays immediate. A
releasing thread lets a waiter go first, or a tight reader starves writers.

C hosts start with the flag set. C code that hands a callback to its own
thread in an OCaml executable calls `arc_threads_begin` first, as the
`dispatch` port does. Entering the runtime from an unannounced thread also
sets the flag, but cannot protect an OCaml thread that is between a load and
its retain at that moment.

`Loaned_field` marks a fused mutable load. It reads the field once, borrows
the value with one thread and retains it with more. `Arc_check` rejects any
use of a loan that would be unsafe while it is only borrowed.

Values are not torn, but racing plain accesses have no ordering guarantee
beyond that. An immediate store or fill that races with a pointer store to
the same array element can leak the pointer; it cannot corrupt memory. The
embedded C backend has one thread and no lock.

`tests/shared_memory` races each kind of access and checks the live count.
`mutable_iter` in `tests/mt_ffi_host.c` does the same from C threads under
ASan and TSan. The TSan build replaces inline `atdecw` with an instrumented
call, since TSan otherwise reports races that those decrements order.

## Module-level values

A value that a module holds lives until exit, so counting its uses only
makes threads contend for its header. `Module_pins` runs before ARC and
calls `ocamlcc_pin_path` when a slot is published. The value becomes
immortal, as do the immutable fields that the unit reads from it, such as
`find` in a `Map.Make` instance, and whatever a pinned closure captures.
`ocamlcc_init_finish` does the same for a unit's block and its fields. ARC
therefore treats `GetGlobal` as immediate and never counts it.

A count can become immortal only while no other thread can change it: a
concurrent increment would wrap it to zero. With threads, only a value with
one reference qualifies. C hosts start that way, so a value with a second
reference stays counted there. A unit's block must be immortal, so one that
does not qualify is copied.

Contents of mutable fields and arrays are never pinned. If a unit reads a
path under a tag test and the value has another shape, one field of that
value can be kept for good. It cannot be freed early.

`tests/module_values` checks which values are counted. Eight domains that
looked up one shared `Map` went from 2,534 to 263 ms, against 249 for stock
OCaml 5.5.0 (median of 3, macOS arm64, 2 million lookups each).

## Borrowed mutable-slot snapshots

A local mutable slot can lend its value to consumers such as byte operations
and pattern tests when the snapshot stays inside the frame and each read
precedes any overwrite on its path. A snapshot across a possible overwrite
keeps a reference to the original value. When both arms of a conditional
leave their result owned by the same slot, the continuation can read the slot
once after the join. This covers a buffer growth arm that stores the new
buffer and a fast arm that keeps the existing buffer. A guarded option payload
can use the same rule when its checked slot snapshot is bound before the
join. The borrow proof still rejects a payload use after a possible slot write.

Private workers can borrow a parameter across calls that leave the caller's
owner in place. `Arc_views.fuse_field_read` also keeps immutable field
projections borrowed across known non-yielding `App` calls (with matching
`borrowed_flags`) and non-yielding `DirectApp` calls as well as unboxed float
operations, unless the owner is consumed or would be kept live across an
allocating continuation; unknown closure callbacks stay retained and inner
`If` tests remain restricted for non-stable snapshots so Perceus `DropReuse`
still reclaims inner nodes. C primitives and native externals borrow their OCaml
arguments under the C ABI. OCaml calls disqualify only values in owning
argument positions. Saturated local calls can forward to another worker's
borrowed positions.

For a local unary record function with a direct return path, a
suspending call may use a private borrowed entry. The caller must
keep the argument in its own frame and include it on the shadow
stack. The worker retains the argument only where ownership transfers.
There is no exported borrowing convention for these calls. The reader
in `examples/fiber_test.ml` covers resumption, exceptions and abandonment.

`Arc_pass.can_lend_field` keeps the load of an immutable field in place
and tracks its directly owned parent until the final read. Only branches
that transfer the field retain it. A child used as the next matched
node can still supply a second reuse token when rebuilding a list.
The `immutable-projection` rule in `tests/ownership_proofs.smt2` checks
the local reference counts and a mutation that drops a live view's owner.

A mutable field can lend its value to the immediately following projection
or other supported local reader. This removes ownership traffic for chains
such as `state.cursor.row` while there is one thread. A snapshot that survives an intervening call or
store keeps its own reference.

Checked `Bytes` word stores can borrow a byte field through nested projections
while the index and unboxed integer value are computed. The receiver stays
live through the access, including when the bounds check raises.

## Immediate-only word arrays

An immutable block whose fields are all tagged or immortal has a zero
scan count, including after constructor reuse. Its payload size stays
available for field access and copying. A computed Obj or atomic pointer
store can restore the full scan count before publishing a managed field.
Blocks with no scanned fields skip cycle-root registration and ordinary
leaf retirement bypasses the drop worklist. Already buffered candidates
bypass registration. The first registration uses `cc_buffer_root`.

An array allocated from immediate elements starts with a zero scan count.
The first pointer store enables scanning before publishing the element. The
mark is sticky and preserves the weak-target bit. Marked arrays scan their
full payload, including indexes beyond 65,535. Generic and address-array
stores, bulk writes, and Obj and atomic field writers maintain the mark.
ARC can skip destruction scans and cycle-root buffering for unmarked
arrays. Raw C allocation keeps conservative scans because callers can
initialize its payload directly.

Recompile objects and stdlib archives built before this store protocol
when using them with this runtime. Earlier generated address-array
stores wrote pointers directly and could miss the scan mark.

A borrowed parameter can receive a byte, scalar, or immediate store. Pointer
stores transfer the new value and borrow the receiver. After excluding
consumed values, a sole remaining parameter can stay borrowed through a
pointer store to a projected child. With multiple candidates, worker
inference conservatively keeps only the direct receiver.

In five paired tterm replay trials, this change and the slot-join change
reduced Unicode medians from 166.88 to 158.46 ms per payload on default
ARC and from 145.47 to 141.24 on single-thread ARC. Plain replay went
from 32.95 to 32.49 and from 31.17 to 30.17 respectively.

Object and archive summaries carry the alternate entry symbol and a mask in
parameter order. The implementation stamp covers both entry points and the
mask. This keeps independently compiled callers tied to the same ownership
contract. An imported call uses the borrowed entry when each borrowed
argument is immediate, already borrowed, or kept alive by the caller.
Local stack slots can lend their current value. A fresh immutable projection
from a direct receiver can feed a known local or imported borrowed worker
when every borrowed position is eligible. A mutable field keeps an owned
snapshot across calls, where an alias or finalizer could replace it. A
dying owned argument selects the owning entry and can be reused by the
callee. Older summaries also select the owning entry.

On the frozen tterm parser workload, restoring the owning calls reduced
CSI allocation from 45.06 to 31.06 words/event and colon allocation from
52.56 to 46.56 words/event on both ARC profiles. Across five paired macOS
ARM64 trials, replay medians in milliseconds per payload went from 31.80 to
33.11 for plain and 164.98 to 168.98 for Unicode on the default runtime,
and from 29.19 to 31.04 and 145.20 to 145.82 on single-thread ARC.

Subtree retirement batches foreign Bigarray owners in traversal-local storage.
Ordinary releases touch no foreign-release TLS. Fiber destruction enters a
deferred scope before dropping nested roots, and callbacks wait until the
traversal and mutator or collector gate have finished. The single-thread
profile keeps its queue in ordinary static storage. Weak lookup starts only
after the inline header test, with the existing fallback for oversized
headers. Single-thread live-object accounting uses atomic snapshots and
load/store updates without atomic read-modify-write.

A lazy option join can return a view of the immutable payload when every arm
leaves that payload owned by the same local slot. An overwrite before a later
use, or a use that transfers ownership, keeps the owning path.

The fiber and foreign-owner branches call out to cold helpers. This keeps
Darwin's dynamic TLS address lookup outside the ordinary release traversal
even when the C compiler hoists TLS addresses out of conditional blocks.


## Runtime split tterm replay

Five interleaved trials compared the split runtime with `a2e88d8` on Apple
M4 Pro using the same plain and Unicode payloads. Both builds of the split
runtime matched the stock parser fixture. Times are median milliseconds per
payload.

| ARC profile | Workload | Baseline | Split runtime | Change |
|---|---|---:|---:|---:|
| Default | Plain | 42.185 | 42.106 | −0.19% |
| Default | Unicode | 157.173 | 156.008 | −0.74% |
| Single-thread with inline ARC | Plain | 36.408 | 36.584 | +0.49% |
| Single-thread with inline ARC | Unicode | 130.752 | 130.547 | −0.16% |

The single-thread small-drop path can insert into its size-class magazine
inline. Spilling a full magazine still calls the allocator.

## Round 4 tterm replay

Five interleaved trials per variant on Apple M4 Pro used the same frozen
plain and Unicode replay payloads and the same tterm sources. The direct
comparison uses the pre-round compiler and runtime and the final Round 4
compiler and runtime. Times are milliseconds per roughly 2 MiB payload.

| ARC profile | Plain before | Plain after | Unicode before | Unicode after |
|---|---:|---:|---:|---:|
| Default | 31.16 | 29.93 | 163.53 | 138.19 |
| Single-thread with inline ARC | 28.57 | 27.05 | 141.55 | 116.72 |

On both profiles, CSI and colon parser allocation went from 45.06 to
31.06 and from 52.56 to 46.56 words per event. All benchmark binaries
matched the stock parser fixture output.

## Bounded incremental cycle slices and finalizer draining

Commit `9a5edbe` adds bounded incremental collection and automatic finalizer
draining for hosted servers so large buffered cycle-root and finalizer bursts
do not stall cooperative fibers:

- `collect_cycles_slice(discover_finalizers, node_budget)` pops roots
  round-robin across shards (`cc_pop_shard_root`, advancing
  `g_cc_shard_cursor`) and clears dead nodes reached from a partial batch
  under shard locks (`cc_forget_candidate_locked`), leaving unvisited roots
  with their bitmap bits and `CC_BUFFERED` intact. Full explicit collections
  (`collect_cycles` / `Gc.full_major`) still pass `node_budget = 0`.
- Bounded finalizer discovery (`finalizers_mark_bounded`) uses a `seen_gen`
  generation counter in `Finalizer`'s existing 4-byte padding to seed a
  rotating window of candidate finalizers and close over every finalizer
  whose target entered the trial map without double-discounting pins.
- `g_cc_waiting` is cleared immediately after unlocking shards and `g_cc_lock`,
  before releasing outgoing edges and freeing dead objects, shrinking the
  FFI mutator-gate stop window.
- `pending_finalizers_tail` makes `append_pending` $O(1)$. Automatic polls
  (`run_finalizers(1)`) skip redundant trials while `DISPATCH_READY` has queued
  callbacks and cap each drain slice at 16 callbacks or 250 µs
  (`pal_monotonic_ns()`).
- `caml_gc_major_slice` and `ocamlcc_arc_collect_slice` run bounded slices;
  `stdlib/stdlib__fiber.ml` calls `ocamlcc_arc_sched_slice()` in `sched_poll`,
  gated behind relaxed loads (`g_cc_queued_slabs < 4 && g_cc_large_roots < 256`).
- Verified in `test_arc_pause_latency`, `asan_arc_pause_latency`,
  `tsan_cc_reserved_race`, `tsan_mt_ffi`, `tests/finalizer_lifecycle.ml`, and
  `tools/memory-profile.py --pause-latency` (before/after pause numbers in
  `docs/runtime-performance.md`).

[^arc-analysis]: `lib/arc_analysis.mli` exposes immutable program facts and ARC queries.
[^arc-check]: `docs/arc-validation.md` lists the rules and assumptions.
[^arc-views]: `lib/arc_views.mli` exposes the local view and reuse rewrites.
[^cycle-runtime]: `collect_cycles` coordinates mutators, the trial table, and finalizer discovery.
[^slab-runtime]: Explicit collection returns the calling thread's magazine slots to their size-class slabs.
