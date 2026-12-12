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
SSA
for target in arm64 arm64_apple; do
    "$1" -t "$target" "$tmp/ops.ssa" > "$tmp/ops.s"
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
done
