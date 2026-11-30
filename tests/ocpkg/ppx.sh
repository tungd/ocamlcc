#!/bin/sh
set -eu

case "$1" in
  /*) ocpkg=$1 ;;
  *) ocpkg=$PWD/$1 ;;
esac
scratch=$(mktemp -d "${TMPDIR:-/tmp}/ocpkg-ppx.XXXXXX")
trap 'rm -rf "$scratch"' EXIT HUP INT TERM
export OCPKG_CACHE="$scratch/cache"
cd "$scratch"
mkdir -p app framework first second library
cat > framework/ocpkg.mod <<'MOD'
module ppxlib
kind static
source_file ppxlib.ml
MOD
cat > framework/ppxlib.ml <<'ML'
let actions = ref []
let register from replacement =
  assert (String.length from = String.length replacement);
  actions := (from, replacement) :: !actions

module Driver = struct
  let standalone () =
    assert (Sys.argv.(1) = "--as-ppx");
    (match Sys.getenv_opt "OCPKG_TEST_PPX_LOG" with
    | None -> ()
    | Some path ->
        let channel = open_out_gen [Open_wronly; Open_append; Open_creat] 0o600 path in
        output_string channel "rewrite\n";
        close_out channel);
    let arguments = Array.length Sys.argv in
    if arguments <> 4 then assert (arguments = 5 && Sys.argv.(2) = "two words");
    let input = In_channel.with_open_bin Sys.argv.(arguments - 2) In_channel.input_all in
    let output = Bytes.of_string input in
    let replace (from, target) =
      for i = 0 to String.length input - String.length from do
        if Bytes.sub_string output i (String.length from) = from then
          Bytes.blit_string target 0 output i (String.length target)
      done
    in
    List.iter replace (List.rev !actions);
    Out_channel.with_open_bin Sys.argv.(arguments - 1)
      (fun channel -> output_bytes channel output)
end
ML
for package in first second; do
  cat > "$package/ocpkg.mod" <<MOD
module $package
kind ppx
source_file registration_$package.ml
path ppxlib => ../framework
MOD
done
printf 'let () = Ppxlib.register "input text" "middletext"\n' > first/registration_first.ml
printf 'let () = Ppxlib.register "middletext" "output one"\n' > second/registration_second.ml
cat > library/ocpkg.mod <<'MOD'
module library
kind static
source .
wrapped Library
path first => ../first
path second => ../second
ppx first
ppx second
MOD
printf 'let number = 1\n' > library/value.ml
printf 'val number : int\n' > library/value.mli
printf 'let () = print_endline "input text"\n' > library/message.ml
cd app
cat > ocpkg.mod <<'MOD'
module app
kind exe
entry main.ml
path first => ../first
path second => ../second
path library => ../library
ppx first
ppx second
test check main.ml
MOD
printf 'let () = Printf.printf "%%d %%s\\n" Library.Value.number "input text"\n' > main.ml

"$ocpkg" tidy
"$ocpkg" vendor --offline
"$ocpkg" build -v --depfile app.d -o program > build.log 2>&1 || { cat build.log; exit 1; }
test "$(./program)" = "output one
1 output one"
grep -F '/first/registration_first.ml' app.d >/dev/null
grep -F '/second/registration_second.ml' app.d >/dev/null
grep -E '/ppx/[0-9a-f]+/data/ppx_driver' app.d >/dev/null
nm program > program.symbols
if grep -Ei 'Registration_(first|second)|Ppxlib' program.symbols; then
  exit 1
fi
"$ocpkg" build -v -o program > build.log 2>&1
grep -F '0 fresh units, 1 cached units' build.log >/dev/null
export OCPKG_TEST_PPX_LOG="$scratch/ppx.log"
: > "$OCPKG_TEST_PPX_LOG"
printf 'let number = 2\n' > ../library/value.ml
"$ocpkg" build -v -j 1 -o program > build.log 2>&1 || { cat build.log; exit 1; }
test "$(./program)" = "output one
2 output one"
rewrites=$(grep -c '^rewrite$' "$OCPKG_TEST_PPX_LOG" || :)
if [ "$rewrites" -ne 1 ]; then
  printf 'expected 1 PPX invocation after a path-package edit, got %s\n' "$rewrites" >&2
  exit 1
fi
: > "$OCPKG_TEST_PPX_LOG"
sed 's/^ppx first$/ppx first "two words"/' ocpkg.mod > edited.mod
mv edited.mod ocpkg.mod
"$ocpkg" build -v --depfile with-args.d -o program > build.log 2>&1
grep -F '1 fresh units, 0 cached units' build.log >/dev/null
test "$(grep -c '^rewrite$' "$OCPKG_TEST_PPX_LOG" || :)" -eq 1
cmp app.d with-args.d

output="$(pwd -P)/program"
cat > build.ninja <<NINJA
rule compile
  command = "$ocpkg" build -v --depfile program.d -o program > build.log 2>&1
  depfile = program.d
  deps = gcc
build $output: compile main.ml ocpkg.mod ocpkg.lock
NINJA
ninja -j1 "$output" || { cat build.log; exit 1; }
grep -F '0 fresh units, 1 cached units' build.log >/dev/null
printf 'let () = Ppxlib.register "middletext" "output two"\n' > ../second/registration_second.ml
ninja -j1 "$output" || { cat build.log; exit 1; }
grep -F '1 fresh units, 0 cached units' build.log >/dev/null
test "$(./program)" = "output two
2 output two"
"$ocpkg" test check > test.log 2>&1
grep -F 'output two' test.log >/dev/null
printf 'merged host PPX, argument and source invalidation, and target isolation: PASS\n'

if [ "${2-}" = --ios-cross ]; then
  "$ocpkg" build --target ios-arm64 --static --depfile ios.d -o libprogram.a
  "$ocpkg" build --depfile host.d -o program
  host_driver=$(grep -oE '/ppx/[0-9a-f]+/data/ppx_driver' host.d)
  ios_driver=$(grep -oE '/ppx/[0-9a-f]+/data/ppx_driver' ios.d)
  test "$host_driver" = "$ios_driver"
  strings libprogram.a | grep -F 'output two' >/dev/null
  nm libprogram.a > ios.symbols
  if grep -Ei 'Registration_(first|second)|Ppxlib' ios.symbols; then
    exit 1
  fi
  printf 'iOS target used the same host PPX driver: PASS\n'
fi
