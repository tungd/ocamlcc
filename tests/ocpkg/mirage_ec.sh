#!/bin/sh
set -eu

runner=$1
case "$runner" in /*) ;; *) runner="$PWD/$runner";; esac
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
cd "$scratch"
"$runner" init mirage-ec-test
"$runner" add mirage-crypto-ec mirage-crypto-rng-unix
cp "$here/mirage_ec_smoke.ml" src/main.ml
"$runner" build -j 1 -o "$scratch/mirage-ec-test"
"$scratch/mirage-ec-test"
