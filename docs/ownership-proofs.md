# ARC ownership rules

Run the [symbolic checks](../tests/ownership_proofs.smt2) with Z3 on
`PATH`, or set `OCC_Z3` to a local solver executable.

```sh
ninja -j1 test_ownership_proofs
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
- **Aliased field store.** In [Codegen_expr](../lib/codegen_expr.ml),
  loading a pointer field retains the value. Storing it back transfers
  this reference and releases the old one. Moving the retain past the
  release preserves the final arithmetic but destroys the object when
  the field is its only owner.
- **Block retirement.** [arc_drop_reuse](../runtime/arc.c) gives out a
  storage token only on the last drop. For a child referenced by any
  number of fields, only a retired block loses its outgoing references.
  The mutation allows retirement with one surviving owner.
- **Allocation.** [arc_alloc_reuse_or](../runtime/arc.c) tries the
  primary token, then a fallback. Each present token must be reused or
  freed exactly once. A reused slot must fit the requested bytes. The
  model assumes [size_class_for](../runtime/arc_internal.h) returns the
  capacity of a suitable slab class or a large-object marker. The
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
- **Native calls.** [ANF lowering](../lib/anf.ml) consults registered
  suspension effects before declaration attributes. Assuming truthful
  effects, a call which switches fibers has shadow protection and one
  which raises gets an exception check in a non-tail position. Returning
  a borrowed argument as an owned result requires a retain, as in
  [ocamlcc_opaque_identity](../runtime/arc.c). The mutation infers no
  suspension from `[@@noalloc]`. See the [code generation checks](../test/native_ffi_test.ml)
  and [native abandonment fixture](../tests/native_ffi/main.ml).

These are hand-written local preservation lemmas about the specified rules.
They assume correct liveness, heap classification and sequential execution.
They cover neither the OCaml and C implementations as a whole nor concurrent
mutation, cycles, weak pointers, finalizers or allocator internals. The
[ARC design](../.okf/concepts/perceus-arc.md) describes those mechanisms.
