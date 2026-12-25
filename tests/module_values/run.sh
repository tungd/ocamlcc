#!/bin/sh
# usage: run.sh occ cc
set -eu
occ=$1 cc=$2
src=$(dirname "$0")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
"$cc" -O1 -Iruntime -c "$src/probe.c" -o "$work/probe.o"
"$occ" build --no-cache --work-dir "$work/w" "$src/shared.ml" "$src/main.ml" \
  --ldflags "$work/probe.o" -o "$work/main"
"$work/main"
if grep -E 'arc_(retain|release)(_val)?\(l %glob' "$work/w/main.ssa"; then
  echo "module blocks are counted" >&2
  exit 1
fi
