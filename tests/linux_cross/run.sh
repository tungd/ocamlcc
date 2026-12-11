#!/bin/sh
set -eu

case "$1" in
  /*) occ=$1 ;;
  *) occ=$PWD/$1 ;;
esac
case "$2" in
  /*) ocpkg=$2 ;;
  *) ocpkg=$PWD/$2 ;;
esac
fixture=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd -P)
if [ -n "${OCC_LINUX_TEST_ARTIFACTS:-}" ]; then
  mkdir -p "$OCC_LINUX_TEST_ARTIFACTS"
  work=$(mktemp -d "$OCC_LINUX_TEST_ARTIFACTS/cross.XXXXXX")
else
  work=$(mktemp -d "${TMPDIR:-/tmp}/ocamlcc-linux-cross.XXXXXX")
  trap 'rm -rf "$work"' EXIT
fi
cd "$work"
work=$(pwd -P)
printf 'Fixture directory: %s\n' "$work"
cp "$fixture/model.ml" "$fixture/main.ml" "$fixture/stub.c" .
export OCC_CACHE="$work/cache" OCPKG_CACHE="$work/cache"

run_linux() {
  arch=$1
  binary=$2
  expected=$3
  case "$arch" in
    amd64) machine=x86-64 ;;
    arm64) machine=aarch64 ;;
  esac
  file "$binary" | tee "$binary.file"
  grep -iE "ELF 64-bit.*${machine}" "$binary.file" >/dev/null
  docker run --rm --platform "linux/$arch" --network none \
    --mount "type=bind,source=$work,target=/work,readonly" \
    "${OCC_LINUX_TEST_IMAGE:-debian:13-slim}" "/work/$binary" > "$binary.out"
  cmp "$expected" "$binary.out"
}

"$occ" build main.ml model.ml stub.c -o occ-host
./occ-host > occ-host.out
printf 'count=42\n' > expected
cmp expected occ-host.out
for arch in amd64 arm64; do
  "$occ" build --target "linux-$arch" main.ml model.ml stub.c -o "occ-$arch"
  run_linux "$arch" "occ-$arch" occ-host.out
done

mkdir src forbidden
cp model.ml src/
cp "$fixture/package_main.ml" src/main.ml
cp "$fixture/json_model.ml" src/
cp src/json_model.ml src/json_model.mli
for tool in ocamlc ocamlopt ocamlfind opam; do
  printf '#!/bin/sh\necho "unexpected host tool: $0" >&2\nexit 1\n' > "forbidden/$tool"
  chmod +x "forbidden/$tool"
done
export PATH="$work/forbidden:$PATH"
cat > ocpkg.mod <<'MOD'
module linux-cross
kind exe
source src
entry src/main.ml
c_source stub.c
require arc-unix 0.1.0
require jsont 0.4.0
ppx ppx_deriving_jsont
MOD

"$ocpkg" tidy
"$ocpkg" vendor
cp ocpkg.lock locked
"$ocpkg" build -j1 --no-progress --depfile host.d
.ocpkg/bin/linux-cross > package-host.out
printf '{"count":42,"input":"unix"}\n' > expected
cmp expected package-host.out

driver_paths() {
  grep -oE '/ppx/[0-9a-f]+/data/ppx_driver' "$1" | sort -u
}
driver_paths host.d > host-drivers
test -s host-drivers
while IFS= read -r driver; do file "$OCPKG_CACHE$driver"; done < host-drivers

for arch in amd64 arm64; do
  binary=".ocpkg/bin/linux-$arch/linux-cross"
  "$ocpkg" build -j1 -v --target "linux-$arch" --depfile "$arch.d" > "$arch.cold.log" 2>&1 || { tail -40 "$arch.cold.log"; exit 1; }
  grep -Fx '5 fresh units, 0 cached units' "$arch.cold.log"
  driver_paths "$arch.d" > "$arch-drivers"
  cmp host-drivers "$arch-drivers"
  run_linux "$arch" "$binary" package-host.out
  "$ocpkg" build -j1 -v --target "linux-$arch" > "$arch.warm.log" 2>&1 || { tail -40 "$arch.warm.log"; exit 1; }
  grep -Fx '1 fresh units, 4 cached units' "$arch.warm.log"
  run_linux "$arch" "$binary" package-host.out
done
cmp locked ocpkg.lock
.ocpkg/bin/linux-cross > after-cross.out
cmp package-host.out after-cross.out
