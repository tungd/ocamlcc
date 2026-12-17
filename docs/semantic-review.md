# Reviewing a change

From a Git-tracked ocpkg project, compare the current files with a revision.

```sh
ocpkg diff HEAD
ocpkg diff HEAD --compact
ocpkg diff main --json
```

The comparison includes uncommitted edits in the workspace. It reads the
baseline directly from Git objects into a temporary directory, so it leaves
the working files and index untouched. It reads regular OCaml source files
and the root `ocpkg.mod` and `ocpkg.lock`. Source symlinks are rejected.
Both versions must typecheck for the comparison. Both use the current
toolchain, path packages and PPX drivers. A different snapshot, dependency
declaration or lock file stops the comparison.

## What changed

The report pairs declarations by qualified symbol and namespace. Each
changed property gets a separate entry, even when a type stays the same.

| Kind | Meaning |
| --- | --- |
| `api` | The printed public declaration changed, appeared or disappeared. An interface can hide private implementation details. |
| `contract` | The parsed `.mli` contract changed. Spacing in the specification is immaterial. |
| `raises` | The compiler's inference about exception propagation changed. |
| `suspends` | The compiler's inference about fiber suspension changed. |

A behavior estimate is `may`, `no` or `unknown`. Unknown means inference
could not classify the function. In JSON, `null` in `before` or `after`
means the property was absent on that side of the comparison.

Each entry lists transitive callers and affected tests from both sides.
This keeps the previous callers visible when a function disappears. The
[semantic queries](semantic-tooling.md) describe what counts as a reference.

For example, suppose `Counter.next` retains its `int -> int` signature and an
edit replaces `ensures r = x + 1` with `ensures r >= x`. The weaker condition
admits `r = x`. The report shows a contract change so a reviewer can decide
whether the new guarantee is acceptable. It does not classify the strength
of a specification. An empty report means the compared properties matched.
An implementation can still behave differently.
