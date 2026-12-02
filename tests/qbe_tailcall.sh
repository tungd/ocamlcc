#!/bin/sh
set -eu

qbe=$1
source=$(dirname "$0")/qbe_tailcall.ssa
case "$(uname -sm)" in
    'Darwin arm64') native=arm64_apple ;;
    'Darwin x86_64') native=amd64_apple ;;
    'Linux aarch64'|'Linux arm64') native=arm64 ;;
    'Linux x86_64') native=amd64_sysv ;;
    'Linux riscv64') native=rv64 ;;
    *) native= ;;
esac
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# Generate an indirect loop for each available argument count. Keep the target
# and the arguments live across a regular C call in the large-frame case.
generate_indirect() {
    awk -v limit="$1" 'BEGIN {
        for (arity = 1; arity <= limit; arity++) {
            print "data $ptr_" arity " = { l $step_" arity " }"
            printf "export function l $step_%d(l %%n", arity
            for (i = 1; i < arity; i++) printf ", l %%a%d", i
            print ") {"
            print "@entry"
            if (arity == limit) print "    %frame =l alloc8 65536"
            print "    %zero =w ceql %n, 0"
            print "    jnz %zero, @done, @step"
            print "@step"
            print "    %code =l loadl $ptr_" arity
            print "    %next =l sub %n, 1"
            if (arity == limit) print "    call $touch(l %frame)"
            printf "    tailcall %%code(l %%next"
            for (i = 1; i < arity; i++) printf ", l %%a%d", i % (arity - 1) + 1
            print ")"
            print "@done"
            if (arity == 1) print "    ret 42"
            else {
                for (i = 1; i < arity; i++) printf "    %%digit%d =l mul %%a%d, %d\n", i, i, i
                print "    %s0 =l copy 0"
                for (i = 1; i < arity; i++) printf "    %%s%d =l add %%s%d, %%digit%d\n", i, i - 1, i
                print "    ret %s" arity - 1
            }
            print "}"
        }
    }'
}

for target in arm64 arm64_apple amd64_sysv amd64_apple amd64_win rv64; do
    case "$target" in
        amd64_sysv|amd64_apple) limit=9 ;;
        arm64|arm64_apple) limit=11 ;;
        amd64_win) limit=4 ;;
        *) limit=8 ;;
    esac
    cat "$source" > "$work/tail.ssa"
    generate_indirect "$limit" >> "$work/tail.ssa"
    "$qbe" -t "$target" -o "$work/$target.s" "$work/tail.ssa"
    if [ "$target" = "$native" ]; then native_limit=$limit; fi
done

reject() {
    target=$1
    instruction=$2
    message=$3
    printf '%s\n' "$instruction" > "$work/invalid.ssa"
    if "$qbe" -t "$target" "$work/invalid.ssa" > "$work/invalid.log" 2>&1; then
        echo "QBE unexpectedly accepted invalid tailcall on $target" >&2
        exit 1
    fi
    grep -F "$message" "$work/invalid.log" > /dev/null
}
reject arm64 'function $bad() {
@entry
    tailcall $callee(l 0, ...)
}' 'tailcall does not support variadic arguments'
reject arm64 'type :result = { l }
function :result $bad() {
@entry
    tailcall $callee()
}' 'tailcall does not support aggregate returns'
for target in arm64 amd64_sysv; do
    reject "$target" 'function $bad() {
@entry
    tailcall $callee(l 1, l 2, l 3, l 4, l 5, l 6, l 7, l 8, l 9)
}' 'tailcall stack arguments exceed incoming area'
done
for target in amd64_win rv64; do
    reject "$target" 'function $bad() {
@entry
    tailcall $callee(l 1, l 2, l 3, l 4, l 5, l 6, l 7, l 8, l 9)
}' 'tailcall arguments must fit in registers'
done

if [ -n "$native" ]; then
    cat > "$work/host.c" <<'C'
#include <stdint.h>
extern int even(long n), odd(long n);
extern long sink_before_tail(long *base, long index, int read);
static long touched;
void touch(volatile char *frame) {
    frame[65535] = (char)++touched;
}
C
    awk -v limit="$native_limit" 'BEGIN {
        for (arity = 1; arity <= limit; arity++) {
            printf "extern long step_%d(long", arity
            for (i = 1; i < arity; i++) printf ", long"
            print ");"
        }
        print "int main(void) {"
        print "    if (even(10000000L) != 1 || odd(10000000L) != 0) return 1;"
        print "    if (step_1(10000000L) != 42) return 2;"
        print "    long values[] = { 0, 41 };"
        print "    if (sink_before_tail(values, 16, 1) != 42 ||"
        print "        (uintptr_t)sink_before_tail(values, 16, 0) != (uintptr_t)&values[1])"
        print "        return 10;"
        for (arity = 2; arity <= limit; arity++) {
            steps = 10000000
            printf "    if (step_%d(%dL", arity, steps
            expected = 0
            for (i = 1; i < arity; i++) {
                printf ", %dL", i
                expected += i * ((i - 1 + steps) % (arity - 1) + 1)
            }
            printf ") != %d) return %d;\n", expected, arity + 1
        }
        print "    return touched != 10000000L;"
        print "}"
    }' >> "$work/host.c"
    cc "$work/$native.s" "$work/host.c" -o "$work/check"
    (ulimit -s 512; "$work/check")
fi
echo 'QBE tail calls: PASS'
