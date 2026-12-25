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

cat > replay.ml <<'ML'
let reraised n =
  try Origin.raise_here n with Origin.Stop as ex -> raise ex

let snapshot f =
  try ignore (f ()); failwith "expected Stop" with Origin.Stop ->
    Printexc.get_raw_backtrace ()

let () =
  Printexc.record_backtrace false;
  assert (Printexc.raw_backtrace_length (snapshot (fun () -> Origin.raise_here 0)) = 0);
  Printexc.record_backtrace true;
  assert (Printexc.raw_backtrace_length (snapshot (fun () -> raise_notrace Origin.Stop)) = 0);
  let bt = snapshot (fun () -> reraised 0) in
  print_string (Printexc.raw_backtrace_to_string bt);
  let first = Printexc.convert_raw_backtrace_slot (Printexc.get_raw_backtrace_slot bt 0) in
  assert (Printexc.Slot.is_raise first);
  assert (Printexc.Slot.name first = Some "Origin.raise_here");
  ignore (snapshot (fun () -> raise Origin.Stop));
  let replay = snapshot (fun () -> Printexc.raise_with_backtrace Origin.Stop bt) in
  let slots = Option.get (Printexc.backtrace_slots replay) in
  assert (Printexc.Slot.location slots.(0) = Printexc.Slot.location first);
  let child = Fiber.create Origin.raise_here in
  let child_bt = snapshot (fun () -> Fiber.resume child 0) in
  let slots = Option.get (Printexc.backtrace_slots child_bt) in
  assert (Printexc.Slot.location slots.(0) = Printexc.Slot.location first);
  print_endline "snapshot restored"
ML
"$occ" build --debug --stdlib-dir "$stdlib" origin.ml replay.ml -o replay
./replay > actual
cat actual
grep -q '^Re-raised at Replay.reraised' actual
grep -q '^snapshot restored' actual

cat > uncaught.ml <<'ML'
let () =
  assert (Printexc.backtrace_status ());
  ignore (Origin.raise_here 0)
ML
"$occ" build --debug --stdlib-dir "$stdlib" origin.ml uncaught.ml -o uncaught
status=0
OCAMLRUNPARAM=b ./uncaught 2>actual || status=$?
cat actual
test "$status" = 2
grep -q '^Fatal error: exception Origin.Stop' actual
grep -q '^Raised at Origin.raise_here' actual
grep -q '^Called from Uncaught' actual

cat > stack.ml <<'ML'
let here () = let bt = Printexc.get_callstack 2 in assert (Printexc.raw_backtrace_length bt > 0); bt
let outer () =
  let bt = here () in
  assert (Printexc.raw_backtrace_length bt = 2);
  print_string (Printexc.raw_backtrace_to_string bt)
let () =
  Printexc.record_backtrace false;
  assert (Printexc.raw_backtrace_length (Printexc.get_callstack 0) = 0);
  outer ()
ML
"$occ" build --debug --stdlib-dir "$stdlib" stack.ml -o stack
./stack > actual
cat actual
grep -q 'Stack.here in file "stack.ml", line 1' actual
grep -q 'Stack.outer in file "stack.ml", line 3' actual

# Standalone programs may have no reference to the Printexc compilation unit.
cat > plain.ml <<'ML'
let () = ignore (Origin.raise_here 0)
ML
"$occ" build --debug --stdlib-dir "$stdlib" origin.ml plain.ml -o plain
status=0
OCAMLRUNPARAM=b ./plain 2>actual || status=$?
cat actual
test "$status" = 2
grep -q '^Raised at Origin.raise_here' actual
grep -q '^Called from Plain' actual

# An uncaught exception still runs at_exit and flushes buffered channels, in
# stock order, whether or not Printexc is linked. The trace survives a hook
# that raises and handles its own exception.
for link in plain printexc; do
  cat > flush.ml <<'ML'
let () =
  at_exit (fun () ->
    (try ignore (Origin.raise_here 0) with Origin.Stop -> ());
    print_string "hook ");
  print_string "buffered ";
  ignore (Origin.raise_here 0)
ML
  if [ "$link" = printexc ]; then
    echo 'let _ = Printexc.to_string' >> flush.ml
  fi
  "$occ" build --debug --stdlib-dir "$stdlib" origin.ml flush.ml -o flush
  status=0
  OCAMLRUNPARAM=b ./flush >actual 2>&1 || status=$?
  cat actual
  test "$status" = 2
  test "$(head -n 1 actual)" = "buffered hook Fatal error: exception Origin.Stop"
  grep -q '^Raised at Origin.raise_here' actual
  grep -Eq '^Called from .*"flush.ml", line 6' actual
  test "$(grep -c '^Raised at' actual)" = 1
done

# An exception from the hook does not hide the original one.
cat > hook.ml <<'ML'
let () =
  at_exit (fun () -> failwith "from hook");
  ignore (Origin.raise_here 0)
ML
"$occ" build --stdlib-dir "$stdlib" origin.ml hook.ml -o hook
status=0
./hook >actual 2>&1 || status=$?
cat actual
test "$status" = 2
grep -q 'Fatal error: exception Origin.Stop' actual
