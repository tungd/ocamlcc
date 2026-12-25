#!/bin/sh
set -eu
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cat > "$tmp/ops.ssa" <<'SSA'
export function l $step(l %x, w %y) {
@start
    %a =l add %x, 1
    %b =l add %x, -8192
    %c =l and %b, 65535
    %d =w xor %y, -2147483648
    %e =l extuw %d
    %mix =l xor %a, %c
    %f =l add %mix, %e
    %g =l sub %f, 4097
    %h =l or %g, 5
    ret %h
}
export function d $plus_zero(d %x) {
@start
    %a =d add %x, d_0
    ret %a
}
export function s $minus_zero(s %x) {
@start
    %a =s sub s_0, %x
    ret %a
}
export function d $negative_zero(d %x) {
@start
    %a =d mul %x, d_-0.0
    ret %a
}
export function d $element(l %array, l %index) {
@start
    %offset =l shl %index, 3
    %addr =l add %array, %offset
    %value =d load %addr
    ret %value
}
export function l $word(l %array, l %index) {
@start
    %offset =l shl %index, 3
    %addr =l add %offset, %array
    %value =l load %addr
    ret %value
}
export function l $other_stride(l %array, l %index) {
@start
    %offset =l shl %index, 2
    %addr =l add %array, %offset
    %value =l load %addr
    ret %value
}
export function l $shared_offset(l %array, l %index) {
@start
    %offset =l shl %index, 3
    %addr =l add %array, %offset
    %value =l load %addr
    %result =l xor %value, %offset
    ret %result
}
export function l $field(l %record, d %v) {
@start
    %p =l add %record, 24
    stored %v, %p
    %q =l add %record, 32760
    %r =l load %q
    ret %r
}
export function w $byte_field(l %record) {
@start
    %p =l add 4095, %record
    %b =w loadub %p
    ret %b
}
export function l $too_far(l %record) {
@start
    %p =l add %record, 32768
    %r =l load %p
    ret %r
}
export function l $odd_field(l %record) {
@start
    %p =l add %record, 259
    %r =l load %p
    ret %r
}
export function l $shared_addr(l %record) {
@start
    %p =l add %record, 32
    %r =l load %p
    %s =l xor %p, %r
    ret %s
}
export function d $live_across_call(l %x, l %y, d %a, d %b) {
@start
    call $opaque()
    %z =l sub %x, %y
    %c =d sub %a, %b
    %f =d sltof %z
    %v =d add %c, %f
    ret %v
}
export function l $large_frame(l %x, l %y) {
@start
    %p =l alloc8 512
    call $escape(l %p)
    %z =l sub %x, %y
    ret %z
}
export function w $branch_zero(l %pointer, w %flag) {
@start
    %null =w ceql %pointer, 0
    jnz %null, @absent, @present
@present
    jnz %flag, @yes, @no
@yes
    ret 7
@no
    ret 9
@absent
    ret 4
}
SSA
for target in arm64 arm64_apple; do
    "$1" -t "$target" "$tmp/ops.ssa" > "$tmp/ops.s"
    grep -Eq 'cbn?z[[:space:]]+x[0-9]+,' "$tmp/ops.s"
    grep -Eq 'cbn?z[[:space:]]+w[0-9]+,' "$tmp/ops.s"
    grep -Eq 'add[[:space:]]+x.*, #1$' "$tmp/ops.s"
    grep -Eq 'sub[[:space:]]+x.*, #2, lsl #12$' "$tmp/ops.s"
    grep -Eq 'and[[:space:]]+x.*, #65535$' "$tmp/ops.s"
    grep -Eq 'eor[[:space:]]+w.*, #2147483648$' "$tmp/ops.s"
    grep -Eq 'sub[[:space:]]+x.*, x[0-9]+$' "$tmp/ops.s"
    grep -Eq 'orr[[:space:]]+x.*, x[0-9]+$' "$tmp/ops.s"
    grep -Eq 'fmov[[:space:]]+d[0-9]+, xzr' "$tmp/ops.s"
    grep -Eq 'fmov[[:space:]]+s[0-9]+, wzr' "$tmp/ops.s"
    grep -Eq 'fadd[[:space:]]+d' "$tmp/ops.s"
    grep -Eq 'ldr[[:space:]]+d[0-9]+, \[x[0-9]+\]' "$tmp/ops.s"
    for reg in d x; do
        test "$(grep -Ec "ldr[[:space:]]+$reg[0-9]+, \[x[0-9]+, x[0-9]+, lsl #3\]" "$tmp/ops.s")" -eq 1
    done
    grep -Eq 'lsl[[:space:]]+x.*, #2$' "$tmp/ops.s"
    grep -Eq 'lsl[[:space:]]+x.*, #3$' "$tmp/ops.s"
    grep -Eq 'str[[:space:]]+d[0-9]+, \[x[0-9]+, #24\]' "$tmp/ops.s"
    grep -Eq 'ldr[[:space:]]+x[0-9]+, \[x[0-9]+, #32760\]' "$tmp/ops.s"
    grep -Eq 'ldrb[[:space:]]+w[0-9]+, \[x[0-9]+, #4095\]' "$tmp/ops.s"
    grep -Eq 'add[[:space:]]+x.*, #8, lsl #12$' "$tmp/ops.s"
    grep -Eq 'add[[:space:]]+x.*, #259$' "$tmp/ops.s"
    grep -Eq 'add[[:space:]]+x.*, #32$' "$tmp/ops.s"
    for bank in x d; do
        for op in stp ldp; do
            grep -Eq "$op[[:space:]]+$bank[0-9]+, $bank[0-9]+, \[x29, [0-9]+\]" "$tmp/ops.s"
        done
    done
    grep -Eq 'str[[:space:]]+x[0-9]+, \[x29, 53[0-9]\]' "$tmp/ops.s"
    grep -Eq 'ldr[[:space:]]+x[0-9]+, \[x29, 53[0-9]\]' "$tmp/ops.s"
    case "$(uname -sm)/$target" in
        'Darwin arm64/arm64_apple'|'Linux aarch64/arm64'|'Linux arm64/arm64')
            cp "$tmp/ops.s" "$tmp/native.s" ;;
    esac
done

if [ -f "$tmp/native.s" ]; then
    cat > "$tmp/check.c" <<'C'
#include <assert.h>
#include <stdint.h>
#include <string.h>
extern uint64_t field(void *, double);
extern unsigned byte_field(void *);
extern uint64_t too_far(void *);
extern uint64_t odd_field(void *);
extern uint64_t shared_addr(void *);
extern double live_across_call(long, long, double, double);
extern long large_frame(long, long);
extern int branch_zero(uint64_t, int);
void opaque(void) {}
void escape(void *p) { memset(p, 1, 512); }
int main(void) {
    static unsigned char buf[32776];
    double d;
    uint64_t n = 123456789;
    memcpy(buf + 32760, &n, sizeof n);
    assert(field(buf, 0.75) == n);
    memcpy(&d, buf + 24, sizeof d);
    assert(d == 0.75);
    buf[4095] = 231;
    assert(byte_field(buf) == 231);
    memcpy(buf + 32768, &n, sizeof n);
    assert(too_far(buf) == n);
    memcpy(buf + 259, &n, sizeof n);
    assert(odd_field(buf) == n);
    memcpy(buf + 32, &n, sizeof n);
    assert(shared_addr(buf) == ((uintptr_t)(buf + 32) ^ n));
    assert(live_across_call(23, 3, 4., 1.5) == 22.5);
    assert(large_frame(100, 42) == 58);
    assert(branch_zero(0, 1) == 4);
    assert(branch_zero(1ULL << 32, 0) == 9);
    assert(branch_zero(1, -1) == 7);
    return 0;
}
C
    "${CC:-cc}" "$tmp/check.c" "$tmp/native.s" -o "$tmp/check"
    "$tmp/check"
fi
