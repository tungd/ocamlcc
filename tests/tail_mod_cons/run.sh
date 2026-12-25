#!/bin/sh
# usage: run.sh occ ocamlopt
# [@tail_mod_cons] functions use constant stack, behave as in stock OCaml, and
# free a result that an exception abandons.
set -eu
occ=$1 ocamlopt=$2
src=$(dirname "$0")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp "$src/main.ml" "$work/stock.ml"
"$ocamlopt" -w -a "$work/stock.ml" -o "$work/stock"
"$work/stock" > "$work/expected"
for mode in release debug; do
  "$occ" build --no-cache --$mode "$src/main.ml" -o "$work/$mode"
  "$work/$mode" > "$work/actual"
  diff -u "$work/expected" "$work/actual"
done
OCC_VALIDATE_ARC=1 "$occ" build --no-cache "$src/leak.ml" -o "$work/leak"
"$work/leak"
echo "tail_mod_cons: PASS"
