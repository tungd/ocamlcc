#!/bin/sh
set -eu

runner=$1
case "$runner" in /*) ;; *) runner="$PWD/$runner";; esac
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
export OCPKG_CACHE="$scratch/cache"
cd "$scratch"
"$runner" init tree-sitter-test
"$runner" add tree_sitter_json
cp "$here/tree_sitter_smoke.ml" src/main.ml
"$runner" build -j 1 -o "$scratch/tree-sitter-test"
"$scratch/tree-sitter-test"
