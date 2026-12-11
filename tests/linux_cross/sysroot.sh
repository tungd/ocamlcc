#!/bin/sh
set -eu

case "$1" in
  /*) ocpkg=$1 ;;
  *) ocpkg=$PWD/$1 ;;
esac
sysroot=$(CDPATH= cd -- "$2" && pwd -P)
work=$(mktemp -d "${TMPDIR:-/tmp}/ocpkg-sysroot.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
export OCPKG_CACHE="$work/cache"
mkdir host-pc
export PKG_CONFIG_PATH="$work/host-pc"
cat > host-pc/zlib.pc <<'PC'
Name: zlib host decoy
Description: This host package must be ignored by target queries
Version: 0.0.1
Cflags: -DHOST_PKG_CONFIG
PC
cat > ocpkg.mod <<'MOD'
module linux-sysroot
kind exe
entry main.ml
c_source zlib.c
pkg_config zlib >= 1.0
MOD
cat > main.ml <<'ML'
external version_major : unit -> int = "zlib_version_major"
let () = Printf.printf "zlib major=%d\n" (version_major ())
ML
cat > zlib.c <<'C'
#include <stdint.h>
#include <zlib.h>
#if defined(HOST_PKG_CONFIG) || !defined(__linux__) || !defined(__x86_64__)
#error Expected Linux amd64 target metadata and headers
#endif
int64_t zlib_version_major(int64_t unit) {
    (void)unit;
    return 2 * (zlibVersion()[0] - '0') + 1;
}
C
"$ocpkg" tidy
"$ocpkg" build -j1 -v --target linux-amd64 --sysroot "$sysroot" -o program
docker run --rm --platform linux/amd64 --network none \
  --mount "type=bind,source=$work,target=/work,readonly" \
  "${OCC_LINUX_TEST_IMAGE:-debian:13-slim}" /work/program > actual
printf 'zlib major=1\n' > expected
cmp expected actual
