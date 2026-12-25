#!/bin/sh
# usage: tsan_link.sh OUT QBE CC HOST.c LIB.ssa STDLIB_DIR RUNTIME.a
# Generated code drops references with inline atomics that ThreadSanitizer
# cannot see, so it reports races that those drops order. Link a copy of the
# generated code that drops them through an instrumented function.
set -eu
out=$1 qbe=$2 cc=$3 host=$4 lib=$5 stdlib=$6 runtime=$7
dir=$(mktemp -d "${TMPDIR:-/tmp}/occ-tsan.XXXXXX")
trap 'rm -rf "$dir"' EXIT
sed 's/=w atdecw \(%[^ ]*\)$/=w call extern $tsan_drop(l \1)/' "$lib" > "$dir/lib.ssa"
for unit in "$stdlib"/*.ssa; do
  sed 's/=w atdecw \(%[^ ]*\)$/=w call extern $tsan_drop(l \1)/' "$unit" > "$dir/std_${unit##*/}"
done
grep -q 'extern $tsan_drop' "$dir/lib.ssa"
! grep -q 'atdecw' "$dir"/*.ssa
cat > "$dir/drop.c" <<'C'
#include <stdatomic.h>
#include <stdint.h>
int tsan_drop(_Atomic uint32_t *refcount)
{
    return atomic_fetch_sub_explicit(refcount, 1u, memory_order_acq_rel) == 1u;
}
C
find "$dir" -name '*.ssa' -print0 |
  xargs -0 -n 1 -P 4 sh -c '"$0" -o "$2.s" "$2" && "$1" -c "$2.s" -o "$2.o"' "$qbe" "$cc"
ar rc "$dir/std.a" "$dir"/std_*.o
"$cc" -g -O1 -fsanitize=thread -pthread "$host" "$dir/drop.c" "$dir/lib.ssa.o" "$dir/std.a" \
  "$runtime" -lm -o "$out"
