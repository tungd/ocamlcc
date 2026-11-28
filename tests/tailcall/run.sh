#!/bin/sh
set -eu

compiler=$1
stdlib=$2
src=$(dirname "$0")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

for mode in debug release; do
    "$compiler" build "--$mode" --no-cache --stdlib-dir "$stdlib" \
        --work-dir "$work/$mode" "$src/m1.ml" "$src/m2.ml" -o "$work/run"
    (ulimit -s 512; "$work/run")
    grep -Eq '^[[:space:]]*tailcall extern \$ocamlcc_M1\.step[._(]' "$work/$mode/m2.ssa"
    grep -Eq '=l call extern \$ocamlcc_M1\.wide[._(]' "$work/$mode/m2.ssa"
    "$compiler" build "--$mode" --no-cache --stdlib-dir "$stdlib" \
        --work-dir "$work/cps-$mode" "$src/cps.ml" -o "$work/cps"
    "$work/cps"
    "$compiler" build "--$mode" --no-cache --stdlib-dir "$stdlib" \
        --work-dir "$work/slow-$mode" "$src/slow.ml" -o "$work/slow"
    "$work/slow"
done
cat > "$work/limits.ml" <<'ML'
let five a b c d e = Sys.opaque_identity (a + b + c + d + e)
let forward n = five n n n n n
ML
"$compiler" compile --target amd64_sysv "$work/limits.ml" -o "$work/sysv.ssa"
"$compiler" compile --target amd64_win "$work/limits.ml" -o "$work/win.ssa"
grep -Eq '^[[:space:]]*tailcall (extern )?\$ocamlcc_Limits\.five[._(]' "$work/sysv.ssa"
grep -Eq '=l call (extern )?\$ocamlcc_Limits\.five[._(]' "$work/win.ssa"
echo 'OCaml direct and indirect tail calls: PASS'
