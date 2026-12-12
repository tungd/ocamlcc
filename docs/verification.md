# Proving an OCaml function

`ocpkg prove` checks a function against its [interface contract](contracts.md)
for every input represented by the selected target model. It uses the same
typed workspace as `ocpkg check`. Install Z3 on the executable search path
or set `OCC_Z3` to its executable. Ordinary builds need no solver.

## Find a failing input

Put this in `src/math.mli` in an ocpkg workspace.

```ocaml
val midpoint : int -> int -> int
(*@ r = midpoint low high
    requires 0 <= low <= high
    ensures low <= r <= high
    ensures r - low = (high - low) / 2 *)
```

Start with this implementation in `src/math.ml`.

```ocaml
let midpoint low high = (low + high) / 2
```

```sh
ocpkg prove Math.midpoint
ocpkg prove Math.midpoint --target embedded --json
```

The first postcondition fails. One witness on the embedded target is
`low = high = 1073741823`. The sum wraps to `-2`, so the result is `-1`.
The solver can choose any violating pair. A repair computes the distance
first, which fits because the inputs are nonnegative and ordered.

```ocaml
let midpoint low high = low + (high - low) / 2
```

```sh
ocpkg prove Math.midpoint --target native
ocpkg prove Math.midpoint --target embedded
ocpkg prove --timeout-ms 10000 --export proofs
```

Omit the symbol to check all contracts in the root workspace. The timeout
applies to each solver invocation. Use [solver replay](proof-solver.md) to
inspect the generated SMT-LIB or turn an unresolved goal into a Lean theorem.
The cache reuses successful checks across unrelated edits. Selecting a
different width or changing a relevant formula changes the proof key.

## Read the report

Each JSON entry in `obligations` names a symbol, the canonical contract,
target integer width, kind of check, location, verdict and cache status.
Locations use one-based lines and zero-based byte columns. A counterexample
includes input values as strings to preserve integer precision. Array models
show lengths and observed indices and values. A payload is meaningful only
for a present option. A loop-state witness can expose a weak invariant even
if that particular state is unreachable from the initial call.

| Status | Meaning |
| --- | --- |
| `proved` | The solver ruled out a violation, or found a satisfying input for the `requires` consistency check. |
| `counterexample` | A model violates a safety check, assertion or postcondition. |
| `inconsistent` | The preconditions admit no modeled input. |
| `unknown` | The solver timed out or returned no decision. |
| `unsupported` | The typed definition is outside the modeled fragment. |
| `blocked` | A prerequisite was unresolved, so the verifier skipped this dependent check. |

Any unresolved check, missing selection, type error or solver failure returns
a nonzero exit status. Typing and solver process errors can stop the command
before a report is available. `ocpkg test --contracts` is separate and
checks executed calls.

## Supply proof steps

Use ordinary assertions as local lemmas. Each must hold under the preceding
conditions. For a local tail-recursive loop, put the invariant first in its
body. The following function has a proof independent of the number of calls.

```ocaml
(* counter.mli *)
val count : int -> int
(*@ r = count n requires n >= 0 ensures r = n *)

(* counter.ml *)
let count n =
  assert (n >= 0);
  let rec loop i sum =
    assert (i >= 0 && i <= n && sum = i);
    if i < n then loop (i + 1) (sum + 1) else sum
  in loop 0 0
```

The verifier checks the initial call, then gives the loop variables fresh
arbitrary integer values satisfying the invariant. It checks the next call
preserves the invariant and strictly increases the first parameter in signed
order. That finite order proves termination and excludes wraparound on a
taken step. On exit, the invariant and failed loop test must imply the
postcondition. Change `sum + 1` to `sum + 2` to see an induction failure.
These assertions are ordinary executable OCaml and retain the normal
compiler settings for assertions.

## Modeled fragment and assumptions

- Direct nonrecursive functions with positional arguments and concrete
  supported interface types. The interface may specialize a more general
  implementation such as `let id x = x`. The verifier follows resolved
  identifiers and compiler primitives. Shadowed operators and unmodeled calls are rejected.
- Signed integers, booleans, scalar options, read-only scalar arrays,
  immutable local bindings, conditionals and exhaustive `match` or `function`
  expressions with simple patterns. Unsupported constructs include arbitrary effects, mutation,
  general recursion and foreign calls. The loop form above supports a
  single recursive binding with integer state and a direct tail call.
- Native integers have 63 bits by default. Embedded integers have 31.
  Operations in the implementation wrap. Contract arithmetic must fit.
  Division truncates toward zero. Division and remainder require nonzero
  divisors. Array reads require both bounds. Checks respect short-circuit
  conditions. Array lengths are bounded by the native payload size or
  embedded field count, with no assumption that a particular device has
  enough free memory to allocate every modeled array.
- A target selects arithmetic and layout assumptions. It does not guarantee
  that the backend can emit every modeled operation. Proofs assume typed
  inputs, stable arrays, the specified primitive semantics and adequate
  resources. They trust the OCaml frontend, symbolic translation, solver,
  proof cache, compiler and runtime. [Compiler checks](verified-compilation.md)
  cover individual transformations with their own assumptions.

Run `ninja -j1 test_proofs` with Z3 for the workspace examples, compiler
checks and [ownership rules](ownership-proofs.md). Add `ninja -j1 test_lean`
with Lean 4 available to check the interactive bridge and the bounds theorem.
The [integration tests](../tests/ocpkg/prove.py) include failing examples
and checks that unrelated edits reuse proofs.
