# eqaf port

Vendored from eqaf 0.10 (MIT): the constant-time equal/compare
library.  The main eqaf library needs no C stubs; unsafe is the
unsafe_stable.ml variant.  eqaf_bigstring/bytes/cstruct and the
attack/clock sub-libraries are not consumed and are not staged.
