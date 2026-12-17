#!/bin/sh
# Verify cross-worktree unit caching, relocatable source paths, and safe pruning.
set -eu
runner=$1
case "$runner" in /*) ;; *) runner="$PWD/$runner";; esac
if [ "$#" -gt 1 ]; then
    OCAMLCC_QBE=$2
    case "$OCAMLCC_QBE" in /*) ;; *) OCAMLCC_QBE="$PWD/$OCAMLCC_QBE";; esac
    export OCAMLCC_QBE
fi
scratch=$(cd "$(mktemp -d)" && pwd -P)
trap 'rm -rf "$scratch"' EXIT
export OCPKG_CACHE="$scratch/cache"
export TERM=dumb

make_worktree() {
    dir=$1
    mkdir -p "$dir/src" "$dir/vendor/keep"
    cat > "$dir/ocpkg.mod" <<'MOD'
module wt-fixture
kind exe
entry src/main.ml
source src
c_source src/cval.c
snapshot fixture.snap
MOD
    printf 'schema 1\n' > "$dir/fixture.snap"
    printf 'keep\n' > "$dir/vendor/keep/keep.txt"
    cat > "$dir/src/answer.mli" <<'MLI'
val value : int
val where : unit -> string
MLI
    cat > "$dir/src/answer.ml" <<'ML'
let value = 42
let where () = __FILE__
ML
    cat > "$dir/src/cval.c" <<'C'
#include <stdint.h>
int64_t wt_cval(int64_t u) {
    (void)u;
#ifdef __OPTIMIZE__
    return (1L << 1) | 1L;
#else
    return (0L << 1) | 1L;
#endif
}
C
    cat > "$dir/src/main.ml" <<'ML'
external cval : unit -> int = "wt_cval"
let () =
  Printexc.record_backtrace true;
  let bt_file =
    try raise Exit with Exit -> Printexc.get_backtrace ()
  in
  let first_line =
    match String.split_on_char '\n' (String.trim bt_file) with
    | l :: _ -> l
    | [] -> ""
  in
  Printf.printf "v=%d c=%d file=%s|%s|%s\n"
    Answer.value (cval ()) __FILE__ (Answer.where ()) first_line
ML
    (cd "$dir" && "$runner" tidy >/dev/null)
}

wt1="$scratch/wt1"
wt2="$scratch/wt2"
make_worktree "$wt1"
make_worktree "$wt2"

mkdir -p "$OCPKG_CACHE/archives"
printf 'keep-archive\n' > "$OCPKG_CACHE/archives/keep.tar.gz"

# 1. Cold Release build in wt1, warm Release build in wt2 hits all 3 OCaml units.
(cd "$wt1" && "$runner" build -v > rel1.out 2> rel1.log)
grep -q "Built wt-fixture (4 compiled, 0 cached" "$wt1/rel1.log"
(cd "$wt2" && "$runner" build -v > rel2.out 2> rel2.log)
grep -q "Built wt-fixture (1 compiled, 3 cached" "$wt2/rel2.log"
if grep -q '^compile .*\.ml' "$wt2/rel2.log"; then
    cat "$wt2/rel2.log" >&2
    exit 1
fi
out1=$("$wt1/.ocpkg/bin/wt-fixture")
out2=$("$wt2/.ocpkg/bin/wt-fixture")
test "$out1" = "$out2"
case "$out2" in
    "v=42 c=1 file=src/main.ml|src/answer.ml|") ;;
    *) echo "unexpected relocatable release output: $out2" >&2; exit 1 ;;
esac

# 2. Cold Debug build in wt1, warm Debug build in wt2 reuses OCaml debug units & keeps local paths.
(cd "$wt1" && "$runner" build --debug -v > dbg1.out 2> dbg1.log)
grep -q "Built wt-fixture (4 compiled, 0 cached" "$wt1/dbg1.log"
(cd "$wt2" && "$runner" build --debug -v > dbg2.out 2> dbg2.log)
grep -q "Built wt-fixture (1 compiled, 3 cached" "$wt2/dbg2.log"
dbg_out=$("$wt2/.ocpkg/bin/wt-fixture")
case "$dbg_out" in
    "v=42 c=0 file=src/main.ml|src/answer.ml|"*"src/main.ml"*) ;;
    *) echo "unexpected relocatable debug output: $dbg_out" >&2; exit 1 ;;
esac

grep -F "$wt2/src/main.ml" "$wt2/.ocpkg/cache/unit-manifest.json" >/dev/null
if grep -F "$wt1" "$wt2/.ocpkg/cache/unit-manifest.json" >/dev/null; then
    echo "wt2 unit-manifest leaked wt1 path" >&2
    exit 1
fi

# 3. Editing wt2 leaves wt1 outputs completely intact.
printf 'let () = print_endline "edited"\n' > "$wt2/src/main.ml"
(cd "$wt2" && "$runner" build >/dev/null)
test "$("$wt2/.ocpkg/bin/wt-fixture")" = "edited"
"$wt1/.ocpkg/bin/wt-fixture" | grep -q '^v=42 c=0 '

# 4. Removing wt2 and pruning preserves archives, vendor, and wt1 binaries & offline rebuilds.
rm -rf "$wt2"
(cd "$wt1" && "$runner" disk --json | python3 -m json.tool > disk.json)
grep -q '"id": *"shared_units"' "$wt1/disk.json"

(cd "$wt1" && "$runner" prune --dry-run --max-size-mb 0 --json > dry.json)
grep -q '"dry_run":true' "$wt1/dry.json"
grep -q '"actual_reclaimed_bytes":0' "$wt1/dry.json"

(cd "$wt1" && "$runner" prune --max-size-mb 0 --json > prune.json)
python3 - "$wt1/prune.json" <<'PY'
import json, sys
r = json.load(open(sys.argv[1]))
assert not r["dry_run"]
assert r["actual_reclaimed_bytes"] > 0
assert r["removed_entries"] > 0
PY

test -f "$OCPKG_CACHE/archives/keep.tar.gz"
test -f "$wt1/vendor/keep/keep.txt"
test -x "$wt1/.ocpkg/bin/wt-fixture"

(cd "$wt1" && "$runner" build --release >/dev/null)
"$wt1/.ocpkg/bin/wt-fixture" | grep -q '^v=42 c=1 file=src/main.ml|'
echo "ocpkg worktree reuse and safe prune: PASS"
