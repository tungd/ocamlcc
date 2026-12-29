# Solver and replay

The proof backend runs a local Z3 executable. An explicit `OCC_Z3` selects
the solver and disables fallback. Otherwise the compiler looks for `z3`
on `PATH`, then beside its own executable, such as `build/bin/z3` in a
checkout. `ocpkg env` shows the resolved path as `OCC_Z3` when available.
The build does not download Z3. The tool
passes arguments directly to the child. The compiler starts Z3 on demand
for uncached SMT obligations from [interface contracts](verification.md).
Capability checks, descriptor checks and [runtime wrappers](contracts.md)
work independently. A solver error produces an `unknown` verdict. With
`--verification error` it fails the check or build.

For a property, the solver receives a negated verification condition.
An `unsat` answer proves the property under the encoded assumptions. A
`sat` answer gives a counterexample with named boolean and signed 31-bit
or 63-bit integer inputs. A separate query checks the feasibility of
`requires` clauses. There, `sat` confirms that at least one input exists
and `unsat` means the preconditions are inconsistent.
The report can show array lengths while the full model remains available in
Z3. An `unknown` answer or a process timeout leaves the obligation open. A
malformed response or a failed solver process is reported as `unknown`
with the failure reason.

## Replay an obligation

```sh
ocpkg prove --export proofs
```

Each exported `.smt2` contains the solver input and a final `(check-sat)`.
The comments identify the obligation, cache key, and mapping from SMT symbols
to source arguments. Export also works for cached proofs. Keep a separate
directory for each review if older versions of the same obligation matter.

Calls introduce a fresh result and guarded assumptions in the caller's
script. The exported files also include the callee checks reached during
verification. Replaying the caller alone assumes the imported guarantee.
The compiler passes `rewriter.bv_sort_ac=false` to Z3 to keep shared
offset and length expressions in source order. This search option stays
outside the SMT-LIB so other consumers can read the same formula. A solver
that explicitly rejects the option receives the query with its defaults.
Timeouts and inconclusive responses still produce `unknown`.

To investigate one file, run `z3 rewriter.bv_sort_ac=false -in -smt2`,
then load the file using
`(include "proofs/FILE.smt2")` with the actual filename. For a satisfiable
condition with a 31-bit input named `v0`, the following session inspects the
witness and tests whether a nonnegative witness also exists.

```smt2
(get-value (v0))
(push 1)
(assert (bvsge v0 (_ bv0 31)))
(check-sat)
(pop 1)
(check-sat)
(exit)
```

After `pop` the final check uses the original assumptions. A proof obtained
under an extra assertion applies only to that restricted case. Editing a replay
or running an interactive session cannot mark the original obligation proved.

## Continue a proof in Lean

The optional [Lean bridge](../tools/proof-to-lean.py) turns a single exported
obligation into an editable Lean 4 theorem. Use Python 3.10 or later and a
Lean installation with `Std.Tactic.BVDecide` (tested with 4.16.0).
For example, after exporting the [midpoint contracts](contracts.md) in
module `Math` to a fresh directory, choose one postcondition.

```sh
ocpkg prove Math.midpoint --export proofs
set -- proofs/Math_midpoint_ensures-*.smt2
python3 tools/proof-to-lean.py "$1" > Replay.lean
lean -j1 -DwarningAsError=true Replay.lean
```

The theorem quantifies over the SMT inputs and retains the intermediate
definitions. It states that the conjunction of **all** asserted constraints,
including the search for a violation, is false. The bridge translates
signed arithmetic to fixed-width `BitVec` operations and read-only arrays to
functions on bit-vector indices. `BitVec.smtSDiv` preserves SMT division by
zero. OCaml division safety is a separate obligation. The bridge rejects
precondition feasibility queries, which need a satisfying witness, and
unsupported commands or terms.

Start with the generated `bv_decide` tactic. If it cannot close the goal,
open the file in a Lean editor and replace the proof after `:= by` with
lemmas or case splits. Compare the theorem statement with a fresh translation
before relying on an edited proof. The SHA-256 comment identifies the exact
exported input. The translation and Lean toolchain remain trusted, including
native evaluation via `Lean.ofReduceBool` when used by `bv_decide`. Lean
results stay outside the `ocpkg` cache.

## Incremental proofs and trust

The shared cache stores successful solver receipts under `proof/`.
`ocpkg` records the keys it uses in `.ocpkg/cache/proof/manifest.txt`.
`occ build --no-cache` skips both receipt reads and writes. The key combines
SHA-256 fingerprints of the solver and verifier executables with the exact
verification script and the required answer. A feasibility receipt
cannot discharge a property even if the formulas are identical.
The package digest index reuses
executable hashes when the file identity, size, modification time and change
time match. Each receipt must match its key. Changing
the query or either executable triggers a fresh solve. The cache excludes
counterexamples, inconsistent preconditions, timeouts, unknown results
and failed invocations. `ocpkg clean` clears the workspace manifest.

A receipt records the solver verdict. It assumes a trusted local cache and
solver, and a correct translation from OCaml to SMT. It does not provide an
independently checked proof certificate. Replay the obligation in a clean
workspace when evaluating results from a different environment.

## Testing

`ninja test_host_proof_solver_test` exercises the process protocol, timeout
and cache behavior. With `OCC_Z3` set or Z3 on the path, the same target runs
live signed-model, array, proof reuse and interactive replay examples.

With Z3 and Lean available, run
`python3 tests/ocpkg/proof_lean.py build/bin/ocpkg`. Set `OCC_LEAN` to the
Lean executable path if needed. The test checks real exports for both integer
widths, rejects an incorrect implementation in Lean, and prints the axioms
that each successful proof uses.
