# Semantic tooling

Run these commands from an ocpkg workspace. They use the project's locked
dependencies, PPX expansion and OCaml typechecker. Add `--json` to any query
for machine-readable output.

```sh
ocpkg api Auth
ocpkg doc Auth.login
ocpkg definition Auth.login
ocpkg references Auth.login
ocpkg context Auth.login --json
ocpkg impact Auth.login
ocpkg impact src/auth.ml
```

## Reading a query

- `api` prints the public signature. An `.mli` constrains this view, keeping
  private helpers and abstract type representations out of the result.
  A nested signature can be addressed by a path such as `Auth.Session.create`.
- `doc` includes documentation attached to the selected declarations.
- `definition` locates the implementation when present and falls back to the
  declaration. Text coordinates start at line 1, column 1. JSON uses one-based
  lines and zero-based byte columns with an exclusive end.
- `references` identifies uses by their resolved OCaml paths, including names
  introduced by `open`. Each result identifies the enclosing binding or module.
  A reference can pass a function as an argument without invoking it.
- `context` combines declarations, documentation, a definition and references.
- `impact` follows reverse references transitively from a symbol, unit or source
  file. It lists affected callers and the registered test names encountered
  along the way.

Results describe the inspected source units. The index tracks value, module
and explicit type paths. Dynamic dispatch and paths through functor applications
can leave uses unresolved. Reachability here describes source dependencies,
so a missing reference alone cannot establish that a change has no effect.

## Incomplete expressions

Use `[%hole]` where an expression is missing. Constrain the type through a
branch or annotation so the compiler can infer useful candidates.

```ocaml
type status = Accepted of string | Rejected

let pending = Rejected

let choose name active =
  if active then Accepted name else [%hole]
```

```sh
ocpkg holes
ocpkg holes src/ticket.ml --json
```

The result gives the source span, expected type, visible local values and
candidate expressions. Here the expected type is `status`, so the
suggestions include `pending`, `Rejected` and `Accepted [%hole]`. Replace
the hole and rerun `ocpkg check`. A candidate can still have the wrong
behavior for the application.

Only the holes query substitutes a temporary expression during typechecking.
Normal checks and builds reject an unresolved `[%hole]`.

For a function with recorded behavior, `context` reports whether a call may
raise or suspend. JSON encodes an inferred possibility as `true`, a ruled-out
effect as `false`, and missing information as `null`. The optional `contract`
field gives the canonical specification for the function. A conservative
call summary alone does not prove a contract.
