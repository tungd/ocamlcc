# Stdlib Overlay

The stdlib builder uses `vendor/ocaml-stdlib/src/` as its source and
prefers any full module or interface provided here.

`tools/stdlib_compat.py` inserts the `*_runtime.ml.inc` fragments into
the pinned Digest, Effect, Lexing, Parsing, Random, and Weak sources. The upstream
files supply their types and public wrappers. `fiber.mli` is the public interface for
`stdlib/stdlib__fiber.ml`.
