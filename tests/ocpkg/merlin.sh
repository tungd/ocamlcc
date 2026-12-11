#!/bin/sh
set -eu

case "$1" in
  /*) ocpkg=$1 ;;
  *) ocpkg=$PWD/$1 ;;
esac
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd -P)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/ocpkg-merlin.XXXXXX")
trap 'rm -rf "$scratch"' EXIT HUP INT TERM
export OCPKG_CACHE="$scratch/editor cache"
export OCPKG_JOBS=1
cd "$scratch"
"$ocpkg" init editor
mkdir -p src/model
printf 'val answer : int\n' > src/model/value.mli
printf 'let answer = 42\n' > src/model/value.ml
printf 'let () = Printf.printf "%%d\\n" Value.answer\n' > src/main.ml
"$ocpkg" merlin
test -f .merlin
grep -F "S $(pwd -P)/src/model" .merlin
grep '^STDLIB ' .merlin
found=$(grep '^B ' .merlin | while IFS= read -r line; do
  if test -f "${line#B }/value.cmi"; then printf found; break; fi
done)
test "$found" = found
if test "${2-}" = --editor; then
  ocamlmerlin single errors -filename src/main.ml < src/main.ml |
    python3 -c 'import json, sys; result = json.load(sys.stdin); assert result["class"] == "return" and result["value"] == [], result'
fi

mkdir -p 'full workspace/app' 'full workspace/library/data'
cd 'full workspace/app'
export OCPKG_CACHE=${OCPKG_MERLIN_TEST_CACHE:-$scratch/editor cache}
cat > ocpkg.mod <<'MOD'
module editor_app
kind exe
entry main.ml
source .
path wire => ../library
MOD
cat > ../library/ocpkg.mod <<'MOD'
module wire
kind static
source data
wrapped Wire
require jsont 0.4.0
ppx ppx_deriving_jsont --cookie "library-name=\"editor fixture\""
MOD
cat > ../library/data/types.ml <<'ML'
type t = { name : string; count : int } [@@deriving jsont]
let encode = Jsont_bytesrw.encode_string jsont
ML
cat > ../library/data/message.ml <<'ML'
let codec = Types.jsont
ML
cat > main.ml <<'ML'
let wire_codec = Wire.Message.codec
let encode msg = Jsont_bytesrw.encode_string wire_codec msg
ML
"$ocpkg" tidy
"$ocpkg" vendor
"$ocpkg" merlin
test -f ../library/data/.merlin
grep -F 'FLG -open Wire__' ../library/data/.merlin
grep -F -- '--as-ppx' ../library/data/.merlin
grep -F 'BH ' .merlin
if test "${2-}" = --editor; then
  for file in main.ml ../library/data/message.ml ../library/data/types.ml; do
    ocamlmerlin single errors -filename "$file" < "$file" |
      python3 -c 'import json, sys; result = json.load(sys.stdin); assert result["class"] == "return" and result["value"] == [], result'
  done
  python3 "$here/merlin_lsp.py" "$PWD" main.ml 0 8 'Wire.Types.t Jsont.t'
  python3 "$here/merlin_lsp.py" "$PWD/../library" data/message.ml 0 6 'Types.t Jsont.t'
  python3 "$here/merlin_lsp.py" "$PWD/../library" data/types.ml 1 42 't Jsont.t'
fi
