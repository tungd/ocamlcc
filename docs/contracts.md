# Interface contracts

`Contracts.parse` reads optional specifications from OCaml interfaces. Put a
`(*@ ... *)` comment after the top-level `val` it specifies.

```ocaml
val midpoint : int -> int -> int
(*@ r = midpoint low high
    requires 0 <= low <= high
    ensures low <= r <= high
    ensures r - low = (high - low) / 2
*)
```

The first line names the result and binds one variable for each parameter, in
declaration order. Each `requires` describes a condition on the inputs. Each
`ensures` describes a property of a normal return. The result variable is
visible only in postconditions. A specification must have at least one clause.

The parser accepts positional arguments and results of type `int`, `bool`,
`unit`, `int option`, `bool option`, or arrays of those types. Use
`Array.length` and `Array.get` to inspect an array, `Array.disjoint` to state
two arrays occupy distinct storage, and `old (Array.get a i)` inside `ensures`
to refer to an array element's entry value. Expressions
support integer literals and arithmetic (`+`, `-`, `*`, `/`, `mod`), ordered
integer comparisons, scalar equality and inequality (`=`, `<>`), booleans
(`true`, `false`, `not`, `&&`, `||`), implication (`->`) and parentheses.
Chained comparisons denote the conjunction of adjacent comparisons.

Use `Option.is_some` to guard access to a payload. In this example, the
first implication skips `Option.get` on `None` and the second constrains the
fallback value. Evaluating `Option.get` on `None` is a contract error.

```ocaml
val resolve : int option -> int
(*@ r = resolve x
    ensures Option.is_some x -> r = Option.get x
    ensures not (Option.is_some x) -> r = 0 *)
```

The syntax is a local subset inspired by [Gospel](https://github.com/ocaml-gospel/gospel).
The parser checks binding, arity and clause types against the declared syntax.
It rejects unsupported types and ambiguous declarations. The normalized
representation keeps preconditions and postconditions visible during review
even when an OCaml signature is unchanged. Successfully parsing a contract
says nothing about whether the implementation satisfies it.

## Compiler diagnostics

The compiler checks declared contracts against typed implementations by
default. The [multi-module example](../examples/mod_lib.mli) declares that
`square` uses no modeled external services. The same declaration on a
file lookup detects an unintended dependency.

```ocaml
val present : string -> bool
(*@ r = present path needs {} *)
```

An implementation that calls `Sys.file_exists path` produces a
`verification` warning pointing to the contract, with the path to the
filesystem call. This check works without Z3. Change the bound to
`needs {filesystem}` if the API intentionally permits that access.
Use [verification modes](verification.md#compiler-diagnostics) to see
all findings as JSON, make them fatal or skip automatic checks.

## Executable checks

Use `--contracts` to check calls across module boundaries in the root project.

```sh
ocpkg build --contracts
ocpkg run --contracts
ocpkg test --contracts
```

Each command reads specifications from source interfaces before comments
disappear during preprocessing. Instrumentation applies to the resulting
implementation after any PPX expansion. The implementation cache key includes
the paired interface source digest and path. Changing only the contract comment
therefore invalidates the instrumented implementation. Dependencies use their
usual builds. Omit the flag for a regular build without runtime checks.

`Contracts.instrument` adds wrappers for exported functions at the end of the
implementation. Each wrapper checks preconditions before invoking the
implementation, calls it once, then checks postconditions on a normal return.
A violation raises `Invalid_argument` with the interface filename, line,
function name and clause kind. Exceptions from the function propagate.
Recursive calls and calls made inside the defining module use the original
binding. Checks apply to fully supplied calls crossing the module boundary.
Use contracts on functions whose partial applications have no side effects.

Assertions use checked native integer arithmetic. Overflow, division by zero,
and modulus by zero are contract errors. Division rounds toward zero and
`min_int mod (-1)` returns zero. Boolean connectives and implication
short-circuit, so a guard can precede a division. Predicate evaluation uses
the standard OCaml operators independently of locally defined operators.

Use [automated verification](verification.md) to check the same interface
contracts across modeled inputs, including target-specific overflow.
The [direct call checks](verification.md#verify-a-call) can use the
guarantee of a helper from the same module or a dependency. Supply
`writes {}` on a helper that reads an array without modifying it.

## Capabilities, regions, and resources

In addition to scalar `requires` and `ensures` predicates, contracts support
optional static effect, mutation, and descriptor ownership clauses in any
order:

- `needs {clock, filesystem, network}` constrains external capabilities; `needs {}`
  rules out modeled external services without disabling value checks. Effect-only
  contracts apply to any function signature, including `unit -> float` or
  higher-order functions, without adding runtime wrappers.
- `writes {dst, ...}` names array parameters the function may mutate. Combined
  with `Array.disjoint a b` and `old (Array.get a i)`, `Proof_lower` models
  region writes and conditional aliasing in `QF_AUFBV` and runtime wrappers
  snapshot `old` arrays via `Stdlib.Array.copy` and check disjointness via `!=`.
- `opens {r}`, `borrows {h}`, and `closes {h}` declare descriptor/handle
  ownership transfer checked statically by `Resource_analysis` across normal
  and exceptional paths (`Fun.protect` and `try ... with`), independent of ARC
  object lifetime.

First-party contracts live directly in `.mli` files (including
[packages/ports/arc-unix/unix.mli](../packages/ports/arc-unix/unix.mli)).
Third-party contract packs live separately as sparse `.mlc` files under
`packages/contracts/` indexed by `packages/contracts/index`, verified offline
against the dependency's compiled `.cmi` signature without entering the
compiler module path. The filename `curl.Multi.mlc` selects the nested
signature `Curl.Multi` in `curl.cmi`. A missing submodule, declaration or
type match prevents importing that contract.

Review the [catalog and ownership tests](library-proofs.md#handle-contracts)
for examples of resource clauses. Native functions without a modeled role
supply an explicit assumption when declared by a dependency contract.
A caller that relies on one receives the same assumption, including
through a wrapper or a protected cleanup. Misuse such as a double close
still produces a conflict.
