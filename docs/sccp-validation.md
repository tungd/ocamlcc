# Checking constant folds

Set `OCC_VALIDATE_SCCP=1` when compiling optimized code to check each
integer computation folded by [Anf_sccp](../lib/anf_sccp.ml). This
works at the target's signed width, 63 bits for QBE or 31 bits for the
embedded C backend. The check runs during compilation and adds no code
to the resulting program. Debug builds skip this optimization.

After substitution of known operands, the compiler proposes a constant.
A [separate interpreter](../lib/sccp_validation.ml) evaluates the
original ANF operation using host integers and reconstructs the target's
signed result from its low bits. A mismatch stops the compilation. The
check rejects any proposed fold of a division or remainder by zero and
any shift outside the supported range. It runs without a solver.

The validation covers integer unary and binary operations, comparisons,
and minimum and maximum selection. It assumes correct substitution of
operands, valid target literals and a host able to represent the target
width. It does not validate block facts, edge reachability, removal of
branches or the later code generator.

```sh
ninja -j1 test_host_sccp_validation_test
```

The [host regression](../test/sccp_validation_test.ml) drives the real
pass through overflow, signed division, logical and arithmetic shifts,
comparisons and exceptional cases. Every accepted example also supplies
an incorrect result which the validator must reject. A malformed 31-bit
operand exercises the rejection path inside the pass.
