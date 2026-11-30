#!/bin/sh
set -eu

case "$1" in
  /*) ocpkg=$1 ;;
  *) ocpkg=$PWD/$1 ;;
esac
scratch=$(mktemp -d "${TMPDIR:-/tmp}/ocpkg-ppx-jsont.XXXXXX")
trap 'rm -rf "$scratch"' EXIT HUP INT TERM
cd "$scratch"
mkdir src forbidden
for tool in ocamlc ocamlfind opam; do
  cat > "forbidden/$tool" <<'SH'
#!/bin/sh
echo "unexpected host tool: $0" >&2
exit 1
SH
  chmod +x "forbidden/$tool"
done
export PATH="$scratch/forbidden:$PATH"
cat > ocpkg.mod <<'MOD'
module fixture
kind exe
source src
entry src/main.ml
require jsont 0.4.0
ppx ppx_deriving_jsont
MOD
cat > src/a_model.ml <<'ML'
type t = { name : string; count : int } [@@deriving jsont]
ML
cp src/a_model.ml src/a_model.mli
cat > src/main.ml <<'ML'
let check = function Ok value -> value | Error msg -> failwith msg
let () =
  let value = A_model.{ name = "native"; count = 42 } in
  let json = check (Jsont_bytesrw.encode_string A_model.jsont value) in
  assert (check (Jsont_bytesrw.decode_string A_model.jsont json) = value);
  print_endline json
ML

"$ocpkg" tidy
"$ocpkg" vendor
"$ocpkg" build -v -o program > build.log 2>&1 || { tail -80 build.log; exit 1; }
test "$(./program)" = '{"name":"native","count":42}'
"$ocpkg" build -v -o program > build.log 2>&1
grep -F '0 fresh units, 3 cached units' build.log >/dev/null
if nm program | grep -Ei '(Ppxlib|Ocaml_common|Ocaml_shadow|Ast_mapper)'; then
  exit 1
fi
printf '\n\ntype t = int -> int [@@deriving jsont]\n' > src/a_model.ml
if "$ocpkg" build -o program > build.log 2>&1; then
  echo "invalid Jsont type unexpectedly compiled" >&2
  exit 1
fi
grep -F 'src/a_model.ml", line 3' build.log >/dev/null || { cat build.log; exit 1; }
printf 'native Jsont deriving, warm cache, and source diagnostics: PASS\n'
