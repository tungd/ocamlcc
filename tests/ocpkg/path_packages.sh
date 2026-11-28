#!/bin/sh
set -eu
unset CDPATH
runner=$1
case "$runner" in /*) ;; *) runner="$PWD/$runner";; esac
if [ "$#" -gt 1 ]; then
    OCAMLCC_QBE=$2
    case "$OCAMLCC_QBE" in /*) ;; *) OCAMLCC_QBE="$PWD/$OCAMLCC_QBE";; esac
    export OCAMLCC_QBE
fi
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
export OCPKG_CACHE="$scratch/cache"
cd "$scratch"

mkdir -p snap/catpkg_src libs/shared libs/lib_b/sub libs/lib_a/gen libs/lib_a/tests app1/src app2/src

cat > snap/catpkg_src/catmod.ml <<'ML'
let base = 10
ML
cat_tree=$(python3 - "$scratch/snap/catpkg_src" <<'PY'
import hashlib, json, pathlib, sys
root = pathlib.Path(sys.argv[1])
rows = []
for p in sorted(root.rglob('*'), key=lambda p: p.as_posix()):
    if p.is_file():
        rel = p.relative_to(root).as_posix()
        digest = hashlib.sha256(p.read_bytes()).hexdigest()
        rows.append([rel, (p.stat().st_mode & 0o111) != 0, digest])
print(hashlib.sha256(json.dumps(rows, separators=(",", ":")).encode()).hexdigest())
PY
)
cat > snap/default.snap <<SNAP
schema 1
pkg catpkg 1.0
  local catpkg_src
  tree $cat_tree
  wrapped Catpkg
  file catmod.ml <= catmod.ml
SNAP

cat > libs/shared/json_one.ml <<'ML'
let offset = 1
ML

cat > libs/lib_b/sub/c_val.h <<'H'
#define LIB_B_CVAL 5
H
cat > libs/lib_b/sub/c_val.c <<'C'
#include <stdint.h>
#include "c_val.h"
int64_t ocaml_libb_cval(int64_t u) {
    (void)u;
    return (int64_t)LIB_B_CVAL * 2 + 1;
}
C
cat > libs/lib_b/b.ml <<'ML'
external c_val : unit -> int = "ocaml_libb_cval"
let total () = Catpkg.Catmod.base + c_val ()
ML
cat > libs/lib_b/skip_me.ml <<'ML'
let broken = unknown_identifier_should_not_compile
ML
cat > libs/lib_b/ocpkg.mod <<'MOD'
module lib_b
kind static
source .
exclude skip_me.ml
wrapped Lib_b
require catpkg 1.0
c_source sub
MOD

cat > libs/lib_a/overridden.ml <<'ML'
let value = 999
ML
cat > libs/lib_a/gen/overridden.ml <<'ML'
let value = 20
ML
cat > libs/lib_a/a.ml <<'ML'
let answer () = Lib_b.B.total () + Overridden.value + Json_one.offset
ML
cat > libs/lib_a/tests/main.ml <<'ML'
let () = assert (A.answer () = 36)
ML
cat > libs/lib_a/ocpkg.mod <<'MOD'
module lib_a
kind static
source .
source_file ../shared/json_one.ml
overlay gen
exclude tests/main.ml
wrapped Lib_a
path lib_b => ../lib_b
test check tests/main.ml tests
MOD

cp snap/default.snap app1/snap.snap
mkdir -p app1/catpkg_src && cp snap/catpkg_src/catmod.ml app1/catpkg_src/catmod.ml
cat > app1/ocpkg.mod <<'MOD'
module app1
kind exe
entry src/main.ml
source src
snapshot snap.snap
path lib_a => ../libs/lib_a
MOD
cat > app1/src/main.ml <<'ML'
let () = Printf.printf "%d\n" (Lib_a.A.answer ())
ML

cp snap/default.snap app2/snap.snap
mkdir -p app2/catpkg_src && cp snap/catpkg_src/catmod.ml app2/catpkg_src/catmod.ml
cat > app2/ocpkg.mod <<'MOD'
module app2
kind exe
entry src/main.ml
source src
snapshot snap.snap
path lib_a => ../libs/lib_a
MOD
cat > app2/src/main.ml <<'ML'
let () = Printf.printf "app2=%d\n" (Lib_a.A.answer ())
ML

# 1. Tidy, vendor only snapshot deps, build, run
(cd app1 && "$runner" tidy && "$runner" vendor --offline && "$runner" query | grep -q "lib_b path")
test ! -d app1/vendor/lib_a
test ! -d app1/vendor/lib_b
out1=$(cd app1 && "$runner" run)
test "$out1" = "36"

# 2. Shared Build_cache hit across second workspace
(cd app2 && "$runner" tidy && "$runner" vendor --offline)
build2_log="$scratch/app2.log"
(cd app2 && "$runner" build -j 1 -o "$scratch/app2.exe" > "$build2_log" 2>&1)
out2=$("$scratch/app2.exe")
test "$out2" = "app2=36"
if grep -q "Built lib_a\|Built lib_b" "$build2_log"; then
    echo "expected app2 to reuse shared cache for lib_a/lib_b" >&2
    cat "$build2_log" >&2
    exit 1
fi

# 3. Live edit inside transitive path package (header & ML) without re-running tidy or vendor
cat > libs/lib_b/sub/c_val.h <<'H'
#define LIB_B_CVAL 8
H
cat > libs/lib_a/gen/overridden.ml <<'ML'
let value = 30
ML
out1_updated=$(cd app1 && "$runner" run)
# base(10) + c_val(8) + value(30) + json_one(1) = 49
test "$out1_updated" = "49"

# 4. Run library test target directly via ocpkg build --test (2-arg test without source_dir)
cat > libs/lib_b/sub/c_val.h <<'H'
#define LIB_B_CVAL 5
H
cat > libs/lib_a/gen/overridden.ml <<'ML'
let value = 20
ML
cat > libs/lib_a/ocpkg.mod <<'MOD'
module lib_a
kind static
source .
source_file ../shared/json_one.ml
overlay gen
exclude tests/main.ml
wrapped Lib_a
snapshot ../../snap/default.snap
path lib_b => ../lib_b
test check tests/main.ml
MOD
(cd libs/lib_a && "$runner" tidy && "$runner" vendor --offline && "$runner" build --test check --depfile "$scratch/lib_a_test.d" -o "$scratch/lib_a_test.exe")
"$scratch/lib_a_test.exe"
grep -q "lib_b/sub/c_val.h" "$scratch/lib_a_test.d"

echo "monorepo path packages: PASS"
