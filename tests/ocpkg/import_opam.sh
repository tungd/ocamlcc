#!/bin/sh
set -eu

case "$1" in
  /*) ocpkg=$1 ;;
  *) ocpkg=$PWD/$1 ;;
esac
root=$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd -P)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/ocpkg-import-opam.XXXXXX")
trap 'rm -rf "$scratch"' EXIT HUP INT TERM
export OCPKG_CACHE="$scratch/cache"
export OCPKG_JOBS=1
cd "$scratch"
mkdir -p metadata/files upstream/src catalog/dep
printf 'let value = 40\n' > catalog/dep/dep.ml
{
  printf 'schema 1\n'
  python3 "$root/tools/stage-package.py" --root catalog/dep --local dep \
    --name test-dep --version 1.10 --module dep.ml
} > catalog/default.snap
printf 'let answer = 0\n' > upstream/src/fixture.ml
cat > metadata/files/answer.patch <<'PATCH'
--- a/src/fixture.ml
+++ b/src/fixture.ml
@@ -1 +1 @@
-let answer = 0
+let answer = Dep.value + 2
PATCH
cat > metadata/fixture.opam <<'OPAM'
opam-version: "2.0"
name: "fixture"
version: "2.0"
license: ["ISC" "MIT"]
depends: [
  "ocaml" {>= "5.5"}
  "dune" {>= "3.17"}
  ("not-in-catalog" | "test-dep" {>= "1.2" & < "2"})
  "missing-test-suite" {with-test}
]
patches: ["answer.patch" "unused.patch" {with-test}]
OPAM
import_opam() {
  python3 "$root/tools/import-opam.py" "$@" --catalog catalog/default.snap \
    --source upstream --source-dir src --ocpkg "$ocpkg"
}
import_opam metadata/fixture.opam --output imported
test "$(cat upstream/src/fixture.ml)" = 'let answer = 0'
grep -F 'pkg fixture 2.0' imported/ocpkg.lock
grep -F 'pkg test-dep 1.10' imported/ocpkg.lock
grep -F 'answer.patch' imported/ports/fixture/.opam-import/metadata.json
(
  cd imported
  "$ocpkg" vendor --offline
  sed 's/^kind static$/kind exe/' ocpkg.mod > app.mod
  printf 'entry main.ml\n' >> app.mod
  mv app.mod ocpkg.mod
  printf 'let () = Printf.printf "%%d\\n" Fixture.answer\n' > main.ml
  test "$("$ocpkg" run)" = 42
)
sed 's/>= "1.2"/>= "1.11"/' metadata/fixture.opam > metadata/conflicting-version.opam
if import_opam metadata/conflicting-version.opam --output invalid > error.log 2>&1; then
  echo 'incompatible snapshot version unexpectedly imported' >&2
  exit 1
fi
test ! -e invalid
grep -F 'test-dep' error.log
grep -F '1.10' error.log
grep -F '1.11' error.log
grep -F 'not-in-catalog' error.log

cp metadata/fixture.opam metadata/conflicting-package.opam
printf 'conflicts: ["test-dep" {>= "1.10"}]\n' >> metadata/conflicting-package.opam
if import_opam metadata/conflicting-package.opam --output invalid > error.log 2>&1; then
  echo 'declared package conflict unexpectedly imported' >&2
  exit 1
fi
test ! -e invalid
grep -F 'test-dep@1.10 conflicts' error.log

COPYFILE_DISABLE=1 tar -czf source.tar.gz upstream
archive_hash=$(python3 -c 'import hashlib; print(hashlib.sha256(open("source.tar.gz", "rb").read()).hexdigest())')
cat > metadata/archive.opam <<OPAM
opam-version: "2.0"
name: "archive-test"
version: "2.0"
url {
  src: "https://example.invalid/source.tar.gz"
  checksum: "sha256=$archive_hash"
}
OPAM
archive_import() {
  python3 "$root/tools/import-opam.py" metadata/archive.opam --catalog catalog/default.snap \
    --archive source.tar.gz --source-dir src --ocpkg "$ocpkg" --output "$1"
}
archive_import archived
grep -F "sha256 $archive_hash" archived/ocpkg.lock
grep -F 'root upstream' archived/ocpkg.lock
printf 'changed\n' >> source.tar.gz
if archive_import invalid > error.log 2>&1; then
  echo 'archive with incorrect digest unexpectedly imported' >&2
  exit 1
fi
test ! -e invalid
grep -F 'sha256 checksum mismatch' error.log
