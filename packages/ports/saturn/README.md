# saturn port

Vendored from saturn 1.0.0 (Apache-2.0? see LICENSE).  On OCaml 5.2+
the vendored atomic.without_contended / domain.ocaml4 / seq.ocaml4.13
conditionals are not compiled; the htbl/bounded_queue dune
concatenation rules are resolved at staging time.
