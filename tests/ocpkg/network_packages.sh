#!/bin/sh
set -eu

case "$1" in
  /*) ocpkg=$1 ;;
  *) ocpkg=$PWD/$1 ;;
esac
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd -P)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/ocpkg-network-packages.XXXXXX")
trap 'rm -rf "$scratch"' EXIT HUP INT TERM
export OCPKG_JOBS=1
cd "$scratch"
cp "$here/network_packages.ml" main.ml
cat > ocpkg.mod <<'MOD'
module network-packages
kind exe
entry main.ml
require optint 0.3.0
require cstruct 6.3.0
require digestif 1.3.1
require encore 0.8.1
MOD
"$ocpkg" tidy
"$ocpkg" vendor
"$ocpkg" verify
output=$("$ocpkg" run)
test "$output" = 'native network packages passed'
printf '%s\n' "$output"
