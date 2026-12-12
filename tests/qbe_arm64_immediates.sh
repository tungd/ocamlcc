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
SSA
for target in arm64 arm64_apple; do
    "$1" -t "$target" "$tmp/ops.ssa" > "$tmp/ops.s"
    grep -Eq 'add[[:space:]]+x.*, #1$' "$tmp/ops.s"
    grep -Eq 'sub[[:space:]]+x.*, #2, lsl #12$' "$tmp/ops.s"
    grep -Eq 'and[[:space:]]+x.*, #65535$' "$tmp/ops.s"
    grep -Eq 'eor[[:space:]]+w.*, #2147483648$' "$tmp/ops.s"
    grep -Eq 'sub[[:space:]]+x.*, x[0-9]+$' "$tmp/ops.s"
    grep -Eq 'orr[[:space:]]+x.*, x[0-9]+$' "$tmp/ops.s"
done
