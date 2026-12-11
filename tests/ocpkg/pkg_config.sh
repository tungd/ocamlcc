#!/bin/sh
set -eu

case "$1" in
  /*) ocpkg=$1 ;;
  *) ocpkg=$PWD/$1 ;;
esac
root=$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd -P)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/ocpkg-pkg-config.XXXXXX")
trap 'rm -rf "$scratch"' EXIT HUP INT TERM
export OCPKG_CACHE="$scratch/cache"
export OCPKG_JOBS=1
export PKG_CONFIG_PATH="$scratch/pc"
cd "$scratch"

mkdir -p 'external sdk/include' 'external sdk/lib' pc app port/c port/headers
printf 'int native_answer(void);\n' > 'external sdk/include/native_fixture.h'
printf 'int native_answer(void) { return 40; }\n' > external.c
cc -c external.c -o external.o
ar rcs 'external sdk/lib/libnative_fixture.a' external.o
cat > pc/ocpkg-native-fixture.pc <<PC
prefix=$scratch/external\ sdk
Name: ocpkg-native-fixture
Description: Test C package for ocpkg
Version: 1.2
Libs: -L\${prefix}/lib -lnative_fixture
Cflags: -I\${prefix}/include -DFIXTURE_SCALE=1
PC
cat > port/c/stub.c <<'C'
#include <stdint.h>
#include <native_fixture.h>
#include "bias.h"
int64_t port_answer(int64_t unit) {
    (void)unit;
    return 2 * (native_answer() * FIXTURE_SCALE + PORT_BIAS) + 1;
}
C
printf '#define PORT_BIAS 2\n' > port/headers/bias.h
printf 'external answer : unit -> int = "port_answer"\n' > port/native_port.ml
cat > port/ocpkg.mod <<'MOD'
module native-port
kind static
source_file native_port.ml
c_source c/stub.c
c_include headers
pkg_config ocpkg-native-fixture >= 1.0
MOD
cat > app/ocpkg.mod <<'MOD'
module native-app
kind exe
entry main.ml
path native-port => ../port
MOD
printf 'let () = Printf.printf "%%d\\n" (Native_port.answer ())\n' > app/main.ml
cd app
"$ocpkg" tidy
test "$("$ocpkg" run)" = 42
sed 's/FIXTURE_SCALE=1/FIXTURE_SCALE=2/' ../pc/ocpkg-native-fixture.pc > updated.pc
mv updated.pc ../pc/ocpkg-native-fixture.pc
test "$("$ocpkg" run)" = 82
sed 's/PORT_BIAS 2/PORT_BIAS 3/' ../port/headers/bias.h > updated.h
mv updated.h ../port/headers/bias.h
test "$("$ocpkg" run)" = 83
sed 's/Version: 1.2/Version: 0.9/' ../pc/ocpkg-native-fixture.pc > updated.pc
mv updated.pc ../pc/ocpkg-native-fixture.pc
if "$ocpkg" build > bad-version.log 2>&1; then
  echo 'incompatible pkg-config version unexpectedly built' >&2
  exit 1
fi
grep -F 'native-port' bad-version.log
grep -F 'ocpkg-native-fixture >= 1.0' bad-version.log

sed 's/Version: 0.9/Version: 1.2/' ../pc/ocpkg-native-fixture.pc > updated.pc
mv updated.pc ../pc/ocpkg-native-fixture.pc
mkdir -p ports
cp -R ../port ports/native-port
{
  printf 'schema 1\n'
  python3 "$root/tools/stage-package.py" --root ports/native-port --name native-port --version 1.0 \
    --local ports/native-port --module native_port.ml --module 'c/stub.c<=c/stub.c' \
    --module 'headers/bias.h<=headers/bias.h'
  printf '  c_include headers\n  pkg_config ocpkg-native-fixture >= 1.0\n'
} > port.snap
cat > ocpkg.mod <<'MOD'
module native-app
kind exe
entry main.ml
snapshot port.snap
require native-port 1.0
MOD
"$ocpkg" tidy
grep -F 'pkg_config ocpkg-native-fixture >= 1.0' ocpkg.lock
"$ocpkg" vendor --offline
test "$("$ocpkg" run)" = 83
"$ocpkg" publish --into published
grep -F -- '-lnative_fixture' published/native-port/ldflags

cp -R ../port/c ../port/headers .
cat > ocpkg.mod <<'MOD'
module native-app
kind exe
entry main.ml
c_source c/stub.c
c_include headers
pkg_config ocpkg-native-fixture
MOD
printf 'external answer : unit -> int = "port_answer"\nlet () = Printf.printf "%%d\\n" (answer ())\n' > main.ml
"$ocpkg" tidy
test "$("$ocpkg" run)" = 83
