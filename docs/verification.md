# Proving an OCaml function

`ocpkg prove` checks a function against its [interface contract](contracts.md)
for every input represented by the selected target model. It uses the same
typed workspace and proof engine as the automatic compiler diagnostics.

## Compiler diagnostics

Declare properties in `(*@ ... *)` comments after top-level `val`
declarations in a [source interface](contracts.md). Checking applies to
the declared properties in the root project. It does not infer a
specification for an unannotated function or prove that every caller
meets a precondition.

| Mode | Effect on `ocpkg check`, `build`, `run` and `test` |
| --- | --- |
| `--verification warn` (default) | Print a warning for each violation, unresolved check or conditional assumption. Successful checks stay quiet. |
| `--verification error` | Emit the same findings as errors and stop before linking or running the affected target. |
| `--verification off` | Skip automatic diagnostics. Explicit proofs and requested runtime wrappers remain independent. |

```sh
ocpkg check --json
ocpkg build --verification error
ocpkg test --verification warn --contracts
occ build math.mli math.ml main.ml --verification error -o main
```

In `ocpkg check --json`, filter `diagnostics` by `code == "verification"`.
Each includes a severity, source location and message. The compiler
reports the first unresolved prerequisite instead of repeating it for
dependent checks. Use `ocpkg prove --json` for the full obligation list,
including successes, assumptions, blocked checks and witness inputs.

`occ build` checks the interfaces in its input list. In a multi-unit
build, the implementation and verifier use the same compiled interface
selected by the build graph. This also works when the two source files
are in different directories or their initial letters differ in case.
The public value slots in the executable therefore follow the declared
signature even when the implementation defines private helpers.
Single-file `occ compile` and `occ compile-embedded` read the adjacent `.mli` with
63-bit and 31-bit integers respectively. `occ compile-mli` checks the
contract syntax alone. Direct file compilation sees the supplied units.
`ocpkg` also resolves library evidence from the selected dependency graph.
The compiler checks the original implementation after PPX expansion,
before any runtime contract wrappers. A cached object does not suppress
diagnostics. The build revisits the typed source for annotated modules,
and follows workspace helpers for `needs` even if their signatures are unchanged.

Capability and descriptor checks run locally. For SMT obligations,
[solver discovery](proof-solver.md) checks `OCC_Z3`, then `PATH` or a
`z3` executable beside the compiler. A missing solver, failure
or timeout produces `unknown` and leaves independent checks available.
Automatic checks allow 10 seconds per solver request. Source with no
contracts never starts a solver. The Linux CI job runs `ninja -j1 test test_proofs`
with Z3 installed.

### Cost of repeated checks

An unchanged `ocpkg check` reuses both satisfiable preconditions and
proved properties. It still checks cached program units. In a local
25-module example on an M4 Pro, 24 functions of the form `let check x = x`
each required `x >= n` and ensured `r >= n`, with a different literal
`n` from 0 through 23. The first check started Z3 48 times and took
3.63 seconds. Each repeat started Z3 zero times. Median elapsed time
over six alternating runs was 0.133 seconds with the default settings
and 0.132 seconds with `--verification off`. These local measurements
include process preflight and a counting wrapper around Z3.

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
target integer width, kind of check (`needs`, `resource`, `writes`, `bounds`,
`region write`, `alias write`, `requires`, `ensures`, `implementation`),
location, verdict, cache status, and a shared compact `summary` object (`symbol`,
`fact`, `status`, `location`, `path`, `caller_count`, `test_count`). Top-level
JSON output also includes `summary_stats` (`reused`, `computed`, `elapsed_ms`)
reflecting per-definition summary caching (`Summary_cache`) keyed by target
bit width, symbol, canonical contract, line-independent typed body fingerprint,
and transitive imported contract/assumption digests. Pass `--compact` to print
single-line summaries matching `ocpkg context`, `ocpkg impact`, and `ocpkg diff`.
Locations use one-based lines and zero-based byte columns. A counterexample
includes input values as strings to preserve integer precision. Array models
show lengths and observed indices and values. A payload is meaningful only
for a present option. A loop-state witness can expose a weak invariant even
if that particular state is unreachable from the initial call.

| Status | Meaning |
| --- | --- |
| `proved` | Discharged statically (`needs`, `resource`, `writes` no-op) or by the SMT solver (`ensures`, `bounds`, `requires` consistency). |
| `conditional` | Capability bound satisfied under explicit native/library assumptions listed in `assumptions`. |
| `conflict` | Static capability (`needs`) or descriptor ownership (`resource`) violation with call path / leak reason. |
| `counterexample` | A model violates a safety check, assertion, region write, alias check, or postcondition. |
| `inconsistent` | The preconditions admit no modeled input. |
| `unknown` | Unresolved dynamic/callback capability edge, solver timeout, or solver returned `unknown`. |
| `unsupported` | The typed definition is outside the modeled scalar/array fragment. |
| `blocked` | A prerequisite was unresolved, so the verifier skipped this dependent check. |

`ocpkg prove` accepts `proved` and explicitly `conditional` results.
Unresolved checks, a missing selection, type errors and solver failures
return a nonzero exit status. Typing errors can prevent a report.
Automatic diagnostics surface conditional assumptions even when the
explicit proof command succeeds. `ocpkg test --contracts` additionally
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
If the loop writes an array, facts about array contents from before the
loop end at its head. State the ones you need in the invariant, for example
`a.(0) = 0`. A `writes` clause keeps facts about the arrays it omits.
These assertions are ordinary executable OCaml and retain the normal
compiler settings for assertions.

## Modeled fragment and assumptions

- Direct nonrecursive functions with positional arguments and concrete
  supported interface types. The interface may specialize a more general
  implementation such as `let id x = x`. The verifier follows resolved
  identifiers and compiler primitives. Shadowed operators and unmodeled calls are rejected.
- Signed integers, booleans, `unit`, scalar options, modeled scalar arrays
  (reads, writes, `Array.length`, `Array.disjoint`, `old (Array.get ...)`),
  immutable local bindings, sequential side effects, conditionals and exhaustive
  `match` or `function` expressions with simple patterns. Unsupported
  constructs include general recursion, unmodeled array element types, foreign
  buffers, and arbitrary external calls. Static capability analysis (`needs`) and
  descriptor ownership analysis (`opens`/`borrows`/`closes`) run deterministically
  without Z3 across arbitrary workspace and imported dependency signatures.
  The loop form above supports a single recursive binding with integer state and
  a direct tail call.
- Native integers have 63 bits by default. Embedded integers have 31.
  Operations in the implementation wrap. Contract arithmetic must fit.
  Division truncates toward zero. Division and remainder require nonzero
  divisors. Array reads require both bounds. Checks respect short-circuit
  conditions. Array lengths are bounded by the native payload size or
  embedded field count, with no assumption that a particular device has
  enough free memory to allocate every modeled array.
- Capability analysis reports `unknown` when it cannot identify the code a
  call runs. Examples are a function read from a reference, record or
  collection, a function returned by an opaque call, and `Lazy.force` on a
  value from elsewhere. A branch with one unresolved target leaves the
  whole call unresolved.
- A target selects arithmetic and layout assumptions. It does not guarantee
  that the backend can emit every modeled operation. Proofs assume typed
  inputs, stable arrays, the specified primitive semantics and adequate
  resources. They trust the OCaml frontend, symbolic translation, solver,
  proof cache, compiler and runtime. [Compiler checks](verified-compilation.md)
  cover individual transformations with their own assumptions.

Run `ninja ocpkg_capabilities ocpkg_library_contracts ocpkg_contract_coverage ocpkg_summary_cache ocpkg_resources ocpkg_memory_profile`
for the non-SMT capability, cross-package contract, catalog coverage, summary
cache, resource lifecycle, and ARC application memory-lifetime checks (`tools/contract-coverage.py`
and `tools/memory-profile.py`). Run `ninja -j1 test_library_proofs` with Z3
and Clang for the [standard library, runtimes, ocpkg, Unix and HTTP ports](library-proofs.md).
The optional `ninja -j1 test_owned_proofs` target also checks selected
functions from the LSQUIC revision pinned by the HTTP/3 connector.
The wider `ninja -j1 test_proofs` target also runs the SMT workspace examples,
compiler checks and [ownership rules](ownership-proofs.md). Add `ninja test_lean`
with Lean 4 available to check the interactive bridge and the bounds theorem.
The [integration tests](../tests/ocpkg/prove.py) include failing examples
and checks that unrelated edits reuse proofs.
