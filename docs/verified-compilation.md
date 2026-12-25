# Translation validation for bounds checks

`Bounds.remove_redundant_checks` checks each proposed removal of a Lambda
bounds check. The optimized native path uses 63-bit signed integers. The
embedded path uses 31-bit signed integers. A missing or rejected certificate
leaves the original checked operation in place. This optimization uses its
own checker and never calls a solver. [Source contracts](verification.md)
can independently invoke Z3 during compilation.

## Replaying a removal

The optional `on_validated` callback receives the lexical hypotheses, target,
index, receiver length, access width and two proof paths. For example, this
records the rewrites of an already typed Lambda expression.

```ocaml
let optimize_and_collect ~int_bits code =
  let certificates = ref [] in
  let on_validated goal proof =
    certificates := (goal, proof) :: !certificates
  in
  let optimized = Bounds.remove_redundant_checks ~int_bits ~on_validated code in
  optimized, List.rev !certificates
```

Call `Bounds.Certificate.verify goal proof` to replay a certificate. The
checker reconstructs admissible edges directly from the hypotheses and
target range. It has no access to the searcher's graph or distances.

Each step from `s` to `d` with weight `w` represents `d - s <= w` over the
mathematical values of the machine integers. A path adds inequalities.
The checker rejects a signed 64-bit overflow while summing weights. It
requires paths proving both `0 <= index` and `index - length <= -width`,
where the width is 1, 2, 4 or 8 elements or bytes as appropriate.

An offset such as `i + 1` denotes a wrapping operation. A proof can use
the equality to mathematical addition only after establishing that the
result fits. Ordered witnesses can use earlier equalities. For example,
`i <= 1073741823` suffices to exclude overflow of `i + 1` in a native
build. The same witness fails on the embedded target. This matters even
when the wrapped index is known to compare less than the array length.

Run `ninja test_host_bounds_test` for positive and negative examples,
including tampered proofs, overflows, and generated native and embedded code.

## Scope

The argument covers the numerical precondition for replacing a checked
access with its corresponding unchecked operation. It assumes the frontend
and optimizer extracted valid lexical facts, identified immutable lengths,
and selected the correct receiver, index, operation and width. The compiler
must also preserve argument evaluation and implement the same access in the
in-bounds case. The validator does not cover arbitrary Lambda transformations,
ARC ownership, generated machine code, or the runtime.

## Mechanized checks

Run `python3 tests/bounds_proofs.py` with `z3` on the executable search path
or set `OCC_Z3` to the solver executable. The runner instantiates
[`bounds_proofs.smt2`](../tests/bounds_proofs.smt2) for each target. Signed
payloads are mathematical integers with explicit modulo reduction. The
model includes range axioms, relation normalization, signed 64-bit addition,
the path induction step, both directions of offset overflow, and the
exceptional branch of single-element and multi-byte checks. A next-element
example exercises the guard over a wrapping index.

Every rule has a negated safety claim and a deliberately weakened or incorrect
alternative. The solver must find the claim's negation unsatisfiable and
produce a satisfiable result for the mutation. These checks concern the
written model. The correspondence between the OCaml checker and the model
remains a review obligation.

## A preservation theorem for the pure fragment

[`proofs/Bounds.lean`](../proofs/Bounds.lean) defines the source evaluator,
an executable optimizer and the theorem `OCamlCC.Bounds.compile_correct`.
Run `python3 tests/bounds_lean.py` with Lean 4 on the search path, or set
`OCC_LEAN` to the executable. The test also changes the upper-bound rule to
check only the first byte and verifies that Lean rejects the safety proof.

The theorem quantifies over every bit width, register file, read function,
program and certificate producer. Evaluation after optimization has the
same result as before, including the distinction between a value, a bounds
exception and a division-by-zero exception. The language has bit-vector
addition, signed guards, let binding, division and reads of 1, 2, 4 or 8
units from one immutable receiver. A read outside the receiver without a
check has an arbitrary result. The theorem therefore cannot depend on
unchecked reads coincidentally trapping.

`replay_sound` proves the difference-path rule by induction on the steps.
`accepted_safe` combines the lower and upper paths. The preservation proof
tracks facts through both branch outcomes. It forgets prior facts on a
register rebind. Concrete examples correspond to cases in
[`test/bounds_test.ml`](../test/bounds_test.ml).

| Regression | Decision in the formal fragment |
| --- | --- |
| `exact_expression` | Both guards refer to the same wrapped `i + 1`. The one-unit check is removed at 31 and 63 bits. |
| `incomplete_word` | A path covering one byte leaves the four-byte check in place. |
| `can_wrap_low` | A nonnegative `i` gives no lower bound on a wrapped `i + 1`. With `i = 1073741823` and length 1 at 31 bits, removing the check would lose the exception. |

The Lean checker models direct lexical paths with mathematical weight
accumulation. The OCaml checker additionally validates range edges,
nonwrapping offset witnesses and signed 64-bit accumulation. The SMT
queries above cover those arithmetic rules. There is no verified extraction
from Lean into the compiler, and the theorem makes no claim about the
complete Lambda language or the native backend.
