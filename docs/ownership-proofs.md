# ARC ownership rules

Run the [symbolic checks](../tests/ownership_proofs.smt2) with Z3 on
`PATH`, or set `OCC_Z3` to a local solver executable.

```sh
python3 tests/ownership_proofs.py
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

These are hand-written local preservation lemmas about the specified rules.
They assume correct liveness, heap classification and sequential execution.
They cover neither the OCaml and C implementations as a whole nor concurrent
mutation, cycles, weak pointers, finalizers or allocator internals. The
[ARC design](../.okf/concepts/perceus-arc.md) describes those mechanisms.
