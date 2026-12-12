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

The parser accepts positional arguments and results of type `int`, `bool` or
arrays of those types. Use `Array.length` to inspect an array. Expressions
support integer literals and arithmetic (`+`, `-`, `*`, `/`, `mod`), ordered
integer comparisons, scalar equality and inequality (`=`, `<>`), booleans
(`true`, `false`, `not`, `&&`, `||`), implication (`->`) and parentheses.
Chained comparisons denote the conjunction of adjacent comparisons.

The syntax is a local subset inspired by [Gospel](https://github.com/ocaml-gospel/gospel).
The parser checks binding, arity and clause types against the declared syntax.
It rejects unsupported types and ambiguous declarations. The normalized
representation keeps preconditions and postconditions visible during review
even when an OCaml signature is unchanged. Successfully parsing a contract
says nothing about whether the implementation satisfies it.
