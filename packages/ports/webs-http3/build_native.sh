#!/bin/sh
# Keep liblsquic's BoringSSL private. The application may also link OpenSSL.
set -eu
source_only=false
if [ "$1" = --lsquic-source ]; then source_only=true; shift; fi
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
compiler=$(CDPATH= cd -- "${2:-$here/../../..}" && pwd)
mkdir -p "$1"
cd "$1"
dir=$PWD

checkout() {
  repo=$1
  commit=$2
  path=${repo##*/}
  if [ ! -e "$path" ]; then git init -q "$path"; fi
  if ! git -C "$path" rev-parse --verify HEAD >/dev/null 2>&1; then
    git -C "$path" fetch -q --depth=1 "https://github.com/$repo.git" "$commit"
    git -C "$path" checkout -q --detach FETCH_HEAD
  fi
  [ "$(git -C "$path" rev-parse HEAD)" = "$commit" ] || { echo "Unexpected $path revision" >&2; exit 1; }
  git -C "$path" diff --quiet HEAD --
}

checkout litespeedtech/lsquic 9bb324434ca2a1c3d48501ee9549404b2dfbcf37
if "$source_only"; then exit 0; fi
checkout google/boringssl e20e8486554098772673b55ea76bb003d0b330e5
git -C lsquic submodule update --init --depth=1
cmake -S boringssl -B sslout -G Ninja -DCMAKE_BUILD_TYPE=Release -DBUILD_TESTING=OFF -DGO_EXECUTABLE=OFF
ninja -C sslout -j1 ssl crypto
cmake -S lsquic -B bsslout -G Ninja -DCMAKE_BUILD_TYPE=Release \
  -DLSQUIC_WEBTRANSPORT=ON -DLSQUIC_BIN=OFF -DLSQUIC_TESTS=OFF \
  -DLIBSSL_DIR="$dir/boringssl" -DLSQUIC_LIBSSL=BORINGSSL \
  -DLIBSSL_LIB_ssl="$dir/sslout/libssl.a" -DLIBSSL_LIB_crypto="$dir/sslout/libcrypto.a"
ninja -C bsslout -j1 lsquic

cc -DLSQUIC_WEBTRANSPORT_SERVER_SUPPORT=1 -I"$dir/boringssl/include" -I"$dir/lsquic/include" \
  -I"$compiler/runtime" -O2 -std=c11 -Wall -Wextra -Werror -Wno-unused-parameter \
  -c "$here/stubs.c" -o "$dir/stubs.o"
xcrun ld -r -arch arm64 -o "$dir/h3.o" "$dir/stubs.o" \
  "$dir/bsslout/src/liblsquic/liblsquic.a" "$dir/sslout/libssl.a" "$dir/sslout/libcrypto.a"
nm -gjU "$dir/stubs.o" | grep '^_arc_h3_' > "$dir/exports"
nmedit -s "$dir/exports" "$dir/h3.o"
ar rcs libwebs_http3_native.a h3.o
cat >webs-http3-native.pc <<EOF
Name: webs-http3-native
Description: Private LSQUIC and BoringSSL for the OCamlCC HTTP/3 connector
Version: 0.1.0
Libs: -L"$dir" -lwebs_http3_native -lc++ -lz
EOF
