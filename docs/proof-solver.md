# Solver and replay

The proof backend runs a local Z3 executable. It looks for `z3` on `PATH`.
To select a specific solver, set `OCC_Z3` to its executable path. The tool
passes arguments directly to the child. Building an ordinary OCaml application
and running [executable contracts](contracts.md) do not invoke Z3.

The solver receives a negated verification condition. A successful `unsat`
answer proves the property under the encoded assumptions. A `sat` answer gives
a counterexample, with named boolean and signed 31-bit or 63-bit integer inputs.
The report can show array lengths while the full model remains available in
Z3. An `unknown` answer or a process timeout leaves the obligation open. A
malformed response or a failed solver process is an error.

## Replay an obligation

```sh
ocpkg prove --export proofs
```

Each exported `.smt2` contains the solver input and a final `(check-sat)`.
The comments identify the obligation, cache key, and mapping from SMT symbols
to source arguments. Export also works for cached proofs. Keep a separate
directory for each review if older versions of the same obligation matter.

To investigate one file, run `z3 -in -smt2`, then load the file using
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

## Incremental proofs and trust

The workspace stores successful solver receipts under `.ocpkg/cache/proof/`.
The key combines SHA-256 fingerprints of the solver and verifier executables
with the exact verification script. Each receipt must match its key. Changing
the query or either executable triggers a fresh solve. The cache excludes
counterexamples, timeouts, unknown results and failed invocations.
`ocpkg clean` clears the workspace cache.

A receipt records the solver verdict. It assumes a trusted local cache and
solver, and a correct translation from OCaml to SMT. It does not provide an
independently checked proof certificate. Replay the obligation in a clean
workspace when evaluating results from a different environment.

## Testing

`ninja -j1 test_host_proof_solver_test` exercises the process protocol, timeout
and cache behavior. With `OCC_Z3` set or Z3 on the path, the same target runs
live signed-model, array, proof reuse and interactive replay examples.
