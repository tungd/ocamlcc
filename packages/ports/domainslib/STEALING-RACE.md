# ARC work-stealing race — investigation and resolution

Status: resolved.

1. **Domainslib task pool (`packages/ports/domainslib/task.ml`)**: replaced
   `Multi_channel` / Saturn work-stealing with a Fiber-backed pool
   (`num_domains:0` runs cooperatively on the calling domain's `Fiber`
   scheduler; positive `num_domains` uses a mutex-protected FIFO and
   notification pipes driving per-worker `Fiber` schedulers — see
   [README.md](README.md)).
2. **Saturn work-stealing deque (`packages/ports/saturn/ws_deque.ml`)**: fixed
   the cross-domain `tab` and slot lifetime races by storing both `tab` and
   its slots in `Stdlib.Atomic.t` (`'a ref Stdlib.Atomic.t array Stdlib.Atomic.t`).
   Under ARC, `Stdlib.Atomic.get` (`caml_atomic_load_field`) retains the array
   or slot cell under the slot's lock before `Stdlib.Atomic.set`
   (`caml_atomic_exchange_field`) can detach and release an old `realloc` array
   or a displaced `'a ref` on wrap-around `push` while a thief speculatively
   reads `a.(t land (cap - 1))` before winning the CAS on `top`. `realloc`
   allocates fresh atomic cells so old and new arrays never alias slots.
   Verified with `ninja ocpkg_saturn_ws_deque`
   (`tests/ocpkg/saturn_stealing_stress.ml`).

3. **Runtime**: plain mutable fields and arrays now have the same protection
   once a second thread exists, so the unmodified upstream pattern no longer
   reads freed memory. `tests/shared_memory` covers it. The two port changes
   above remain.

The investigation notes below document the original crash and diagnosis.

## Symptom

Any domainslib task pool with concurrent work stealing crashes with
SEGV after a short run. Verified configurations:

- `Task.setup_pool ~num_domains:0` — fully green (parallel_for,
  Task.run, teardown, Chan send/recv).
- `~num_domains:1` with `parallel_for` — crashes (the grow-realloc
  path races with the single stealer).
- `~num_domains:2` — crashes quickly, both in `parallel_for` and in
  `teardown_pool`'s Quit path.

Reproduce: stage the domainslib port into an ocpkg workspace
(`packages/ports/domainslib`) and run a `parallel_for` pool with
`~num_domains:2`. macOS crash reports land in
`~/Library/Logs/DiagnosticReports/<exe>-*.ips`.

## Crash signature

The faulting thread is a worker domain:

```
arc_retain_val
ocamlcc_gen_array_get
Domainslib__Multi_channel.recv_poll_repeated
Domainslib__Multi_channel.recv
```

i.e. an `Array.unsafe_get`-style load inside saturn's deque returned a
bogus pointer and the retain crashed reading its header. On some runs
the main thread faults instead, inside `Ws_deque.pop_as` with an
immediate (`x0 = 1`) where a block pointer was expected.

## Root cause analysis

Saturn's `Ws_deque` (packages/ports/saturn/ws_deque.ml) stores the
slot array in a mutable record field `tab`. The owner reallocates it
in two places:

- push: grow (`capacity lsl 1`) when full,
- pop_as: shrink (`capacity lsr 1`) when three-quarters empty.

`realloc` builds the new array (`ArrayExtra.blit_circularly`), then
stores `q.tab <- new_a` — an ARC field store, which releases the old
array. A stealer concurrently does `let a = q.tab in ...` and reads
slots from it. The stealer's retain of that field load happens on
another thread with no synchronization tying it to the owner's
release: when the stealer's retain lands after the owner's release
dropped the count to zero, the stealer reads a freed array — exactly
the observed `gen_array_get`/`arc_retain_val` SEGV.

The single-threaded control test passes: borrowing a record field,
storing a replacement, and using the borrow afterwards is correctly
retained by the ARC borrow checker. The race is specific to
concurrent field loads versus stores across domains.

```ocaml
(* control: works single-threaded *)
type t = { mutable tab : int array }
let r = { tab = Array.make 16 0 } in
let a = r.tab in
r.tab <- Array.make 16 1;
Printf.printf "%d\n" a.(3)   (* 7 — the borrow was retained *)
```

## What was ruled out

- The saturn protocol itself: the owner/stealer handoff (CAS on top,
  steal reading slot t only after winning the CAS) is protocol-correct
  and passes when no realloc interleaves (a 1000-push probe with one
  stealer, no growth, is green).
- Struct-copy padding (`Multicore_magic.copy_as_padded`) of the deque
  record is not the problem; the padded record survives single-domain
  use.
- The domainslib effect-based `Task.await` was already adapted away
  (spins on the promise); the crash is unrelated to fibers.

## Investigation directions

1. Codegen check: disassemble `Ws_deque.pop_as` /
   `recv_poll_repeated` and confirm whether the stealer's `q.tab`
   load is retained (and where the retain sits relative to the array
   element load). If the load is treated as a pure borrow across the
   element read, the window is structural.
2. Runtime option: field stores could keep the released block alive
   until a cross-domain epoch/quiescence point (expensive), or
   field-load-and-use patterns could force a retain at the load site
   (cheap but affects every mutable-field read).
3. Library option (most contained): pin saturn's deque ownership —
   e.g. an epoch counter bumped on every realloc; stealers validate
   the epoch after the CAS and retry on mismatch, so they never read a
   replaced tab. This is confined to `packages/ports/saturn/
   ws_deque.ml` and would unblock multi-domain pools without runtime
   changes.
4. Regardless of fix, a regression probe belongs in
   `packages/ports/domainslib`'s workspace: parallel_for with two
   domains and enough chunk pushes to force realloc growth.

## Reproduction probes

The bisect that isolated teardown versus parallel_for (run from an
ocpkg workspace staging the domainslib port):

```ocaml
module T = Domainslib.Task

let test n =
  print_string ("--- setup " ^ string_of_int n ^ "...\n"); flush stdout;
  let pool = T.setup_pool ~num_domains:n () in
  print_string "setup ok\n"; flush stdout;
  let v = T.run pool (fun () -> 7) in
  print_string ("run ok: " ^ string_of_int v ^ "\n"); flush stdout;
  (try T.teardown_pool pool with e ->
     Printf.printf "teardown raised: %s\n" (Printexc.to_string e));
  print_string "teardown ok\n"; flush stdout

let () =
  test 0;  (* green *)
  test 1;  (* green *)
  test 2;  (* crashes after "run ok: 7" *)
  print_string "all ok\n"
```

And the parallel_for variant that crashes even at one spawned domain
(forces deque growth while the stealer is active):

```ocaml
let pool = T.setup_pool ~num_domains:1 () in
let out = T.run pool (fun () ->
  let buffer = Buffer.create 64 in
  T.parallel_for pool ~start:1 ~finish:20 ~body:(fun i ->
    Buffer.add_string buffer (Printf.sprintf "%d," (i * i)));
  Buffer.contents buffer)
in
T.teardown_pool pool
```

Note: the SEGV takes down the whole process group, so run the binary
directly (not under a shell pipeline that must survive).
