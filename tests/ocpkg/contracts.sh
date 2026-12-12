#!/bin/sh
set -eu
case "$1" in /*) tool=$1 ;; *) tool=$PWD/$1 ;; esac
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
export OCPKG_CACHE="$scratch/cache"
mkdir "$scratch/src" "$scratch/test"
cd "$scratch"
cat > ocpkg.mod <<'MOD'
module range
kind exe
entry src/main.ml
source src
snapshot local.snap
test checks test/checks.ml test
MOD
echo 'schema 1' >local.snap
cat > src/range.mli <<'ML'
val midpoint : int -> int -> int
(*@ r = midpoint low high
    requires 0 <= low <= high
    ensures low <= r <= high
    ensures r - low = (high - low) / 2
*)
ML
cat > src/range.ml <<'ML'
let midpoint low high = (low + high) / 2
ML
cat > src/main.ml <<'ML'
let () =
  try Printf.printf "%d\n" (Range.midpoint max_int max_int)
  with Invalid_argument msg -> print_endline msg
ML
cat > test/checks.ml <<'ML'
let () = assert (Range.midpoint 2 4 = 3)
ML
"$tool" tidy
"$tool" vendor --offline
test "$("$tool" run)" = -1
"$tool" run --contracts >checked.out
grep -F 'range.mli:4: midpoint ensures' checked.out
"$tool" build --contracts -v >build.out 2>build.log
grep -F '0 fresh units, 3 cached units' build.log
cat >> test/checks.ml <<'ML'
let () =
  match Range.midpoint 5 3 with
  | exception Invalid_argument msg -> print_endline msg
  | _ -> failwith "precondition omitted"
ML
"$tool" test --contracts checks >tests.out
grep -F 'range.mli:3: midpoint requires' tests.out

# The CMI remains unchanged when only a postcondition changes.
cat > src/range.mli <<'ML'
val midpoint : int -> int -> int
(*@ r = midpoint low high requires low <= high ensures r = -1 *)
ML
test "$("$tool" run --contracts)" = -1
cat > src/range.mli <<'ML'
val midpoint : int -> int -> int
(*@ r = midpoint low high requires low <= high ensures r = low + high *)
ML
"$tool" run --contracts >overflow.out
grep -F 'midpoint ensures (arithmetic overflow)' overflow.out
echo '(*@ invalid *)' >>src/range.mli
if "$tool" build --contracts >invalid.out 2>invalid.log; then exit 1; fi
grep -F 'range.mli:3:' invalid.log
test "$("$tool" run)" = -1

cat > src/range.mli <<'ML'
val resolve : int option -> int
(*@ r = resolve x
    ensures Option.is_some x -> r = Option.get x
    ensures not (Option.is_some x) -> r = 0 *)
val checked : int option -> int
(*@ r = checked x ensures r = Option.get x *)
val decide : bool -> bool option
(*@ r = decide x ensures Option.is_some r && Option.get r = x *)
ML
cat > src/range.ml <<'ML'
let resolve = function None -> 0 | Some n -> n
let checked = resolve
let decide b = Some b
ML
cat > src/main.ml <<'ML'
let () =
  assert (Range.resolve None = 0);
  assert (Range.resolve (Some 14) = 14);
  assert (Range.decide false = Some false);
  match Range.checked None with
  | exception Invalid_argument msg -> print_endline msg
  | _ -> failwith "unchecked Option.get None"
ML
"$tool" run --contracts >options.out
grep -F 'range.mli:6: checked ensures (Option.get None)' options.out
