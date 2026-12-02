#!/bin/sh
set -eu

case "$(uname -sm)" in
    'Linux aarch64'|'Linux arm64') target=arm64; atomics=-mno-outline-atomics ;;
    'Linux x86_64') target=amd64_sysv; atomics= ;;
    *) echo 'freestanding Linux: skipped on this host'; exit 0 ;;
esac

compiler=$1
qbe=$2
cc=${3:-cc}
here=$(dirname "$0")
source="$here/freestanding_linux"
runtime="$here/../runtime"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

compile_runtime_unit() {
    "$cc" -std=c11 -O2 -D_GNU_SOURCE -DOCAMLCC_SINGLE_THREAD_RC -DOCAMLCC_FREESTANDING \
        -ffreestanding -ffunction-sections -fdata-sections -fno-stack-protector \
        ${atomics:+"$atomics"} -I"$runtime" -c "$1" -o "$2"
}

set -- "$work/pal_ctx.o"
for unit in arc slab cycle weak primitives closure fiber builtins; do
    compile_runtime_unit "$runtime/$unit.c" "$work/$unit.o"
    set -- "$@" "$work/$unit.o"
done
compile_runtime_unit "$runtime/pal.c" "$work/pal.o"
compile_runtime_unit "$source/linux_freestanding.c" "$work/syscalls.o"
"$cc" -c "$runtime/pal_ctx.S" -o "$work/pal_ctx.o"
"$cc" -c "$source/linux_start.S" -o "$work/start.o"

build_program() {
    input=$1
    output=$2
    shift 2
    "$compiler" compile --target "$target" --nostdlib --nopervasives \
        --inline-single-thread-rc "$input" -o "$work/program.ssa"
    "$qbe" -t "$target" -o "$work/program.s" "$work/program.ssa"
    "$cc" -c "$work/program.s" -o "$work/program.o"
    ar rcs "$output.a" "$work/program.o" "$@"
    # The host supplies startup and the PAL instead of the archive owning them.
    "$cc" -nostdlib -static -no-pie -Wl,--gc-sections \
        "$work/start.o" "$work/pal.o" "$work/syscalls.o" "$output.a" -o "$output"
}

build_program "$source/kernel.ml" "$work/kernel" "$@"
readelf -lW "$work/kernel" > "$work/segments"
readelf -dW "$work/kernel" > "$work/dynamic"
if grep -Eq '^[[:space:]]+(INTERP|DYNAMIC|TLS)[[:space:]]' "$work/segments" ||
   grep -q '(NEEDED)' "$work/dynamic"; then
    cat "$work/segments" "$work/dynamic" >&2
    exit 1
fi
"$work/kernel"

cat > "$work/raises.ml" <<'ML'
external raise : exn -> 'a = "%raise"
exception Stop
let () = raise Stop
ML
build_program "$work/raises.ml" "$work/raises" "$@"
status=0
"$work/raises" || status=$?
test "$status" -eq 134
echo 'freestanding Linux: PASS'
