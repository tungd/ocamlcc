#!/bin/sh
set -eu
qbe=$1
cc=${2:-cc}
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

cat > "$tmp/atomic.ssa" <<'SSA'
export function $inc_ref(l %p) {
@start
    atincw %p
    ret
}

export function w $dec_ref(l %p) {
@start
    %last =w atdecw %p
    ret %last
}

export function $dec_dead(l %p) {
@start
    %unused =w atdecw %p
    ret
}

export function w $no_forward_inc(l %p) {
@start
    %a =w loaduw %p
    atincw %p
    %b =w loaduw %p
    %d =w sub %b, %a
    ret %d
}
SSA

"$qbe" -t arm64_apple "$tmp/atomic.ssa" > "$tmp/arm64_apple.s"
grep -q 'stadd[[:space:]]\+w17, \[x' "$tmp/arm64_apple.s"
grep -q 'ldaddal[[:space:]]\+w17, w.*, \[x' "$tmp/arm64_apple.s"
grep -q 'ldaddal[[:space:]]\+w17, wzr, \[x' "$tmp/arm64_apple.s"

for tgt in arm64 arm64_apple_ios; do
    "$qbe" -t "$tgt" "$tmp/atomic.ssa" > "$tmp/$tgt.s"
    grep -q 'ldxr[[:space:]]\+w17, \[x' "$tmp/$tgt.s"
    grep -q 'ldaxr[[:space:]]\+w17, \[x' "$tmp/$tgt.s"
    grep -q 'stlxr[[:space:]]\+w16, w17, \[x' "$tmp/$tgt.s"
    if grep -q 'w18' "$tmp/$tgt.s"; then
        echo "unexpected w18 in $tgt LL/SC sequence" >&2
        exit 1
    fi
done

for tgt in amd64_sysv amd64_apple; do
    "$qbe" -t "$tgt" "$tmp/atomic.ssa" > "$tmp/$tgt.s"
    grep -q 'lock addl \$1, (%' "$tmp/$tgt.s"
    grep -q 'sete %' "$tmp/$tgt.s"
    if ! sed -n -E '/^_?dec_dead:$/,/^\/\* end function dec_dead/p' "$tmp/$tgt.s" |
         grep -q 'lock subl \$1, (%'; then
        echo "$tgt: dead-result atdecw did not emit a locked decrement" >&2
        exit 1
    fi
done

"$qbe" -t rv64 "$tmp/atomic.ssa" > "$tmp/rv64.s"
grep -q 'amoadd\.w zero, t6, (' "$tmp/rv64.s"
grep -q 'amoadd\.w\.aqrl' "$tmp/rv64.s"

# Host executable check: pthread stress + dead-result atdecw + no stale load forwarding
cat > "$tmp/host.c" <<'C'
#include <assert.h>
#include <pthread.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>

extern void inc_ref(uint32_t *p);
extern uint32_t dec_ref(uint32_t *p);
extern void dec_dead(uint32_t *p);
extern uint32_t no_forward_inc(uint32_t *p);

static uint32_t shared_rc = 1u;
static _Atomic uint32_t zero_hits = 0u;

static void *worker(void *arg)
{
    (void)arg;
    for (int i = 0; i < 50000; i++) {
        inc_ref(&shared_rc);
        if (dec_ref(&shared_rc) != 0u)
            atomic_fetch_add_explicit(&zero_hits, 1u, memory_order_relaxed);
    }
    return NULL;
}

int main(void)
{
    uint32_t x = 10u;
    assert(no_forward_inc(&x) == 1u);
    assert(x == 11u);
    dec_dead(&x);
    assert(x == 10u);

    pthread_t ts[4];
    for (int i = 0; i < 4; i++)
        assert(pthread_create(&ts[i], NULL, worker, NULL) == 0);
    for (int i = 0; i < 4; i++)
        assert(pthread_join(ts[i], NULL) == 0);
    assert(shared_rc == 1u);
    assert(atomic_load_explicit(&zero_hits, memory_order_relaxed) == 0u);
    assert(dec_ref(&shared_rc) == 1u);
    assert(shared_rc == 0u);
    puts("PASS qbe_atomic_rc");
    return 0;
}
C

case "$(uname -sm)" in
    'Darwin arm64') host_tgt=arm64_apple ;;
    'Darwin x86_64') host_tgt=amd64_apple ;;
    'Linux aarch64'|'Linux arm64') host_tgt=arm64 ;;
    'Linux x86_64') host_tgt=amd64_sysv ;;
    'Linux riscv64') host_tgt=rv64 ;;
    *) echo "qbe_atomic_rc: skipped runtime check on $(uname -sm)"; exit 0 ;;
esac

"$qbe" -t "$host_tgt" "$tmp/atomic.ssa" > "$tmp/host_atomic.s"
"$cc" -std=c11 -O2 -pthread "$tmp/host.c" "$tmp/host_atomic.s" -o "$tmp/test"
"$tmp/test"
