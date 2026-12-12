#!/bin/sh
# Check Printexc on an executable built from separate source files.
set -eu
case "$1" in /*) occ=$1 ;; *) occ=$PWD/$1 ;; esac
stdlib=$PWD/build/stdlib
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cd "$tmp"
cat > origin.ml <<'ML'
exception Stop
let raise_here n =
  if n = 0 then raise Stop else n
ML
cat > main.ml <<'ML'
let caller n =
  Origin.raise_here n + 1
let () =
  Printexc.record_backtrace true;
  try ignore (caller 0) with Origin.Stop ->
    let bt = Printexc.get_raw_backtrace () in
    print_string (Printexc.raw_backtrace_to_string bt)
ML
"$occ" build --debug --stdlib-dir "$stdlib" origin.ml main.ml -o app
./app > actual
cat actual
grep -Eq '^Raised at .*origin.ml", line 3, characters 16-26$' actual
grep -Eq '^Called from .*main.ml", line 2, characters 2-21$' actual
grep -Eq '^Called from .*main.ml", line 5, characters 13-23$' actual
