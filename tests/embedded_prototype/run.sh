#!/bin/sh
set -eu

cd "$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
source=tests/embedded_prototype
out=build/embedded_prototype
mkdir -p "$out"

ninja -j1 build/host/ocamlcc.cmxa
ocamlopt -I +compiler-libs -I +unix -I +str -I build/host/lib \
    -c -o "$out/emit.cmx" "$source/emit.ml"
ocamlopt -I +compiler-libs -I +unix -I +str -I build/host/lib \
    ocamlcommon.cmxa unix.cmxa str.cmxa build/host/ocamlcc.cmxa \
    "$out/emit.cmx" -o "$out/emit"

"$out/emit" "$source/score.ml" > "$out/score.c.tmp"
mv "$out/score.c.tmp" "$out/score.c"
"${CC:-cc}" -std=c11 -O2 -Wall -Wextra -Werror -I"$source" \
    "$source/probe.c" "$source/arc.c" "$out/score.c" -o "$out/probe"
"$out/probe"
