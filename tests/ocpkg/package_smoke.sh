#!/bin/sh
set -eu

runner=$1
package=$2
case "$runner" in /*) ;; *) runner="$PWD/$runner";; esac
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
cd "$scratch"
"$runner" init "$package-smoke"
shift 2
"$runner" add "$package" "$@"
cp "$here/${package}_smoke.ml" src/main.ml
"$runner" run -j 1
