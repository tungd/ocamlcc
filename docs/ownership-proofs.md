# ARC ownership rules

These proofs cover the rules. [Arc_check](arc-validation.md) checks that
each compiled function follows them.

Run the [symbolic checks](../tests/ownership_proofs.smt2) with Z3 on
`PATH`, in `build/bin`, or selected by `OCC_Z3`.

```sh
ninja test_ownership_proofs
```

Each pair of queries asks Z3 for a counterexample. The first must return
`unsat`. The second uses a deliberate compiler or runtime mistake under
the same assumptions and must return `sat`. This also checks that the
premises admit an execution. The runner rejects missing answers, unknown
results, solver errors and timeouts. To inspect a witness, insert
`(get-model)` after its `(check-sat)` in a copy of the file and run
`z3 copy.smt2`.

## What is proved

For a mortal heap object, the incoming strong reference count equals the
number of its owning references. Multiple names may point to one object.
`outside` counts unaffected owners. A local transition must keep every
needed reference live and leave an exact count for the next step. The
model uses mathematical integers and assumes counts fit the runtime's
non-immortal range.

- **Transfer.** [Arc_analysis.atom_operands](../lib/arc_analysis.ml)
  distinguishes borrowed and consuming positions.
  [Arc_pass.prepare_consumed](../lib/arc_pass.ml) can spend a dead
  owner's reference once. With any positive number of consuming uses,
  the remaining positions each require a retain. A borrowed capture, a
  live owner or a simultaneous borrow preserves the source reference.
  The mutation incorrectly spends a borrowed capture.
- **Immediate comparison.** For two signed, odd machine words, comparing
  the tagged words gives the same order as comparing the untagged payloads.
  Neither argument owns a heap reference. Accepting just one odd operand
  could skip a release in the mixed case. The [native example](../examples/primitives_test.ml)
  exercises both cases and the exception path.
- **Immutable projection.** A branch may read a child through its parent
  and pass any number of owned copies onward. [Arc_pass](../lib/arc_pass.ml)
  keeps the parent while the view is live and retains each transferred
  reference before the parent can retire. The model allows several fields
  to alias the child and other roots to own the parent. The mutation
  forgets a live view when deciding whether to release the parent.
- **Aliased field store.** In [Codegen_expr](../lib/codegen_expr.ml),
  loading a pointer from a mutable field retains the value. Storing it back transfers
  this reference and releases the old one. Moving the retain past the
  release preserves the final arithmetic but destroys the object when
  the field is its only owner.
- **Block retirement.** [arc_drop_reuse](../runtime/arc.c) gives out a
  storage token only on the last drop. For a child referenced by any
  number of fields, only a retired block loses its outgoing references.
  The mutation allows retirement with one surviving owner.
- **Field transfer.** [Codegen_expr.take_fields](../lib/codegen_expr.ml)
  recognizes consecutive, distinct loads of an immutable prefix immediately
  before its owner is dropped. [arc_take_fields](../runtime/arc.c) can move
  the selected references out of a unique ordinary block. A shared or weak
  target retains the selected references first. The model counts aliases in
  both the prefix and the remaining fields. Ignoring the weak flag allows a
  concurrent upgrade to leave two owners of the same reference.
- **Recursive descent.** [Arc_analysis.Descent](../lib/arc_analysis.ml)
  checks each recursive edge. The model assumes a rooted parent and shows
  that one step through an immutable field keeps its child live, including
  when the child is returned. The mutation crosses a mutable edge that a
  callback can overwrite. [Fiber tests](../examples/fiber_test.ml) exercise
  suspension, exceptions, abandonment and removal of a second root.
- **Slab root indexing.** Two different aligned headers in a 64 KiB page
  cannot select the same word and bit in the [root bitmap](../runtime/arc_internal.h).
  A mutation truncates the bit index to five bits. The separate
  [race test](../tests/cc_reserved_race.c) exercises concurrent access.
- **Mutator entry.** In a sequentially consistent order, an
  [entrant](../runtime/arc.c) publishes its presence before it rechecks
  the gate. A [trial](../runtime/cycle.c) closes the gate before it
  reads the count. The model excludes both missing each other during
  this interval. The mutation checks the gate only before entering.
- **Allocation.** [arc_alloc_reuse_or](../runtime/arc.c) tries the
  primary token, then a fallback. Each present token must be reused or
  freed exactly once. A reused slot must fit the requested bytes. The
  model uses the capacity of the class returned by
  [size_class_for](../runtime/arc_internal.h) or a large-object marker.
  The [C checks](library-proofs.md#integer-operations-in-c) separately
  prove first fit against the actual class tables for every 32-bit total. The
  mutation accepts two matching large-object markers as proof of fit.
  See `test_slab_class_boundaries` in
  [the runtime tests](../tests/stdlib_runtime.c) for concrete boundaries.
- **Unwind.** [Arc_pass.unwind_cleanup](../lib/arc_pass.ml) releases
  ordinary owners, same-frame borrowed owners and mutable slots leaving
  scope. References kept for a handler and the transferred exception
  survive, even if they all alias. The mutation forgets the same-frame
  owners. The concrete [mutable-slot tests](../test/arc_mutlet_test.ml)
  exercise scope exits.
- **Suspended fibers.** [Arc_views.rewrite_reuse](../lib/arc_views.ml)
  extends a shadow batch with open tokens. After return, shadow entries
  disappear without releasing values. An error frees the tokens before
  unwinding. If the fiber is abandoned,
  [fiber_free_buffers](../runtime/fiber.c) drains the roots and tokens.
  The mutation misses the exceptional token pop. The
  [runtime tests](../tests/stdlib_runtime.c) exercise both resumption
  and abandonment of a real batch.
- **Borrowed calls that suspend.** A private worker can borrow a live
  caller reference or an owner held by a loop or join in that frame.
  The model follows that owner through return, exception handling and
  abandonment. Removing the worker's suspension effect omits the shadow
  entry and leaks the reference on abandonment. See the
  [worker tests](../test/borrowed_parameters_test.ml) and the
  [fiber lifetime checks](../examples/fiber_test.ml).
- **Native calls.** [ANF lowering](../lib/anf.ml) consults registered
  suspension effects before declaration attributes. Assuming truthful
  effects, a call which switches fibers has shadow protection and one
  which raises gets an exception check in a non-tail position. Returning
  a borrowed argument as an owned result requires a retain, as in
  [ocamlcc_opaque_identity](../runtime/arc.c). The mutation infers no
  suspension from `[@@noalloc]`. See the [code generation checks](../test/native_ffi_test.ml)
  and [native abandonment fixture](../tests/native_ffi/main.ml).

These are hand-written local preservation lemmas about the specified rules.
They assume correct liveness, heap classification and sequential transitions.
The weak upgrade and field overwrite are explicit events in two models.
The checks do not prove the C memory ordering, the collector or allocator
as a whole, finalizer behavior, or the complete compiler and runtime. The
[ARC design](../.okf/concepts/perceus-arc.md) describes those mechanisms.
