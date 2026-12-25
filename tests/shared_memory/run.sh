#!/bin/sh
# Every case is a separate process, because a use after free can stop it.
set -eu

occ=$1
source=$(dirname "$0")/main.ml
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

"$occ" build "$source" -o "$work/main"
"$work/main" >"$work/cases"
xargs -n 1 -P 3 sh -c '
    perl -e "alarm 30; exec @ARGV" "$1/main" "$2" >"$1/$2.log" 2>&1 || echo "$2 (exit $?)" >>"$1/failed"
' sh "$work" <"$work/cases"
if [ -s "$work/failed" ]; then
    cat "$work"/*.log
    echo 'shared mutable memory: FAIL'
    sort "$work/failed"
    exit 1
fi
echo 'shared mutable memory: PASS'
