#!/bin/sh
set -eu

qbe=$1
source=$(dirname "$0")/qbe_cold_layout.ssa
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

for target in arm64 arm64_apple amd64_sysv amd64_apple amd64_win rv64; do
    "$qbe" -t "$target" -o "$work/$target.s" "$source"
    # Both calls have side effects. The first call in the assembly must
    # belong to the successful path and fall through from the branch.
    awk '
        /hot_path|ocamlcc_set_exn/ {
            if (seen++ == 0 && $0 !~ /hot_path/) exit 1
        }
        END { if (seen != 2) exit 1 }
    ' "$work/$target.s"
done

cat >"$work/check.c" <<'C'
#include <stdint.h>
#include <assert.h>
static int hot, cold;
void hot_path(void) { hot++; }
void ocamlcc_set_exn(int64_t code) { cold += code; }
extern int64_t choose(int64_t code);
int main(void)
{
    assert(choose(0) == 1 && hot == 1 && cold == 0);
    assert(choose(3) == 2 && hot == 1 && cold == 3);
    return 0;
}
C
"$qbe" -o "$work/native.s" "$source"
cc "$work/native.s" "$work/check.c" -o "$work/check"
"$work/check"
echo 'QBE cold-block layout: PASS'
