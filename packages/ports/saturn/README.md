# saturn port

Vendored from saturn 1.0.0 (Apache-2.0? see LICENSE).  On OCaml 5.2+
the vendored atomic.without_contended / domain.ocaml4 / seq.ocaml4.13
conditionals are not compiled; the htbl/bounded_queue dune
concatenation rules are resolved at staging time.

## Adaptation: ARC-safe `Ws_deque.tab`

`ws_deque.ml` stores `tab` as `'a ref array Stdlib.Atomic.t` instead of
a plain `mutable` field. Under ARC, `Stdlib.Atomic.get`
(`caml_atomic_load_field`) retains the array under `atomic_field_lock`
before `Stdlib.Atomic.set` (`caml_atomic_exchange_field`) can release a
replaced `realloc` buffer on another domain. Verified by
`ninja ocpkg_saturn_ws_deque`.
