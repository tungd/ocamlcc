# str port

Vendored from OCaml 5.5.0 (otherlibs/str, LGPL-2.1-only with the
OCaml linking exception) at the pinned commit f5238509.  strstubs.c
(the backtracking NFA regex engine) is ported to the ARC runtime:
values via number/integer, blocks via arc_alloc, results retained per
the owned-result ABI, and Invalid_argument/Failure raised through the
runtime's predef-exception construction.  The no-match return is a
fresh zero-length block (upstream returns the canonical empty atom;
Str only tests Array.length = 0).  Domain.DLS is used by str.ml for
the last-match result and is provided by the vendored stdlib.
