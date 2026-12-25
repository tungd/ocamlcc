# Checking ARC output

Set `OCC_VALIDATE_ARC=1` to check the ownership of every function that
[Arc_pass](../lib/arc_pass.ml) emits, for both the QBE and embedded C
backends. CI sets it for every build. A violation stops the compilation and names the function and
the value. The check adds no code to the program and needs no solver.

[Arc_check](../lib/arc_check.ml) does not repeat the pass's liveness
analysis. It walks each path of the finished ANF and counts the references
the frame holds. It rejects a path unless:

- a value is read only while a reference held by this frame, its caller,
  its closure or its owner keeps it alive
- each owned value, mutable slot and reuse token is given up exactly once
  before a return, unwind, jump or loop exit
- paths that meet, and each loop iteration, agree on what is held
- the shadow stack lists exactly the held references at a call that can
  suspend, and pops match pushes
- a value read from a mutable field that is not retained (a loan, below) is
  only released, and is read only before the next operation that could
  overwrite the field
- an operation that can raise is followed by an exception check, unless its
  failure returns directly to the caller

A path on which a value is known to be immediate places no demand on its
count. The checker derives this from tag tests, constant constructors and
zero tests.

## What it assumes

The checker shares the operand, effect and immediate tables in
[Arc_analysis](../lib/arc_analysis.ml) with the pass. An error in those
tables affects both. It takes the pass's list of borrowed parameters and
checks each callee and call against it. It trusts imported entry
conventions, the references that code generation adds to field loads and
overwrites, and the C runtime. It does not prove that a projected field is
immutable.

It does not model a second thread. A `Loaned_field` load marks each place
where that matters: with one thread the value is borrowed from its owner,
and with more the generated code retains it. The checker accepts only what
is safe both ways. The [thread test](../tests/shared_memory/main.ml) covers
the runtime half of that rule.

[ownership-proofs.md](ownership-proofs.md) covers the local rules and the
runtime state transitions symbolically.

## Regression

```sh
ninja test_host_arc_check_test
```

The [test](../test/arc_check_test.ml) has a handwritten term for each rule.
It then compiles a set of source programs, removes and duplicates each
retain, release, token free and shadow operation in turn, and requires the
checker to reject every variant.
