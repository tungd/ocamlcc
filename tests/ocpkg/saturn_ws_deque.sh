#!/bin/sh
set -eu

runner=$1
case "$runner" in /*) ;; *) runner="$PWD/$runner";; esac
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
export OCPKG_CACHE="$scratch/cache"
cd "$scratch"
"$runner" init saturn-ws-deque-test
"$runner" add saturn
cp "$here/saturn_stealing_stress.ml" src/main.ml
"$runner" build -o "$scratch/saturn-ws-deque-test"
for _i in 1 2 3 4 5; do
  "$scratch/saturn-ws-deque-test" 3
done
