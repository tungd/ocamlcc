#!/bin/sh
set -eu

runner=$1
case "$runner" in /*) ;; *) runner="$PWD/$runner";; esac
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
export OCPKG_CACHE="$scratch/cache"
cd "$scratch"
"$runner" init domainslib-test
"$runner" add domainslib arc-unix

cat > src/main.ml <<'ML'
module Task = Domainslib.Task
module Chan = Domainslib.Chan

let assert_invalid f =
  match f () with
  | _ -> failwith "expected Invalid_argument"
  | exception Invalid_argument _ -> ()

let parallel_tasks () =
  let caller = Domain.self () in
  let pool = Task.setup_pool ~num_domains:2 () in
  let worker_count = Atomic.make 0 in
  let release = Atomic.make false in
  let on_worker () =
    assert (Domain.self () <> caller);
    Atomic.incr worker_count;
    while not (Atomic.get release) do Domain.cpu_relax () done
  in
  Task.run pool (fun () ->
    let first = Task.async pool on_worker in
    let second = Task.async pool on_worker in
    while Atomic.get worker_count < 2 do Domain.cpu_relax () done;
    let visits = Array.init 128 (fun _ -> Atomic.make 0) in
    let jobs = Array.mapi (fun i count ->
      Task.async pool (fun () -> Atomic.incr count; string_of_int i)) visits in
    Atomic.set release true;
    Task.await pool first;
    Task.await pool second;
    Array.iteri (fun i job ->
      assert (Task.await pool job = string_of_int i);
      (* Repeated await on completed promise returns the same result. *)
      assert (Task.await pool job = string_of_int i);
      assert (Atomic.get visits.(i) = 1)) jobs;
    let count = Atomic.make 0 in
    Task.parallel_for pool ~chunk_size:1 ~start:1 ~finish:128
      ~body:(fun i -> ignore (Atomic.fetch_and_add count i));
    assert (Atomic.get count = 8256));
  Task.teardown_pool pool

let cooperative_io () =
  let caller = Domain.self () in
  let pool = Task.setup_pool ~num_domains:1 () in
  let input, output = Fiber.pipe () in
  let input_started = Atomic.make false in
  let output_done = Atomic.make false in
  Task.run pool (fun () ->
    let reader = Task.async pool (fun () ->
      assert (Domain.self () <> caller);
      Atomic.set input_started true;
      let readiness = Fiber.fd_wait ~timeout_ms:2000 input Fiber.Direction.Read in
      if readiness <> Fiber.Wait_result.Ready then
        failwith "waiting for I/O did not free the worker for another task";
      let data = Bytes.create 1 in
      assert (Fiber.fd_read input data 0 1 = 1);
      Bytes.get data 0) in
    while not (Atomic.get input_started) do Domain.cpu_relax () done;
    let writer = Task.async pool (fun () ->
      assert (Domain.self () <> caller);
      assert (Fiber.fd_write output (Bytes.of_string "x") 0 1 = 1);
      Atomic.set output_done true) in
    (* Don't let the caller help: both requests must run on the one worker. *)
    while not (Atomic.get output_done) do Domain.cpu_relax () done;
    Task.await pool writer;
    assert (Task.await pool reader = 'x'));
  Fiber.fd_close output;
  Fiber.fd_close input;
  Task.teardown_pool pool

let local_fiber_cooperation () =
  let pool = Task.setup_pool ~num_domains:0 () in
  let input, output = Fiber.pipe () in
  let log = ref [] in
  Task.run pool (fun () ->
    let reader = Task.async pool (fun () ->
      log := "reader_wait" :: !log;
      let readiness = Fiber.fd_wait ~timeout_ms:2000 input Fiber.Direction.Read in
      assert (readiness = Fiber.Wait_result.Ready);
      let data = Bytes.create 1 in
      assert (Fiber.fd_read input data 0 1 = 1);
      log := "reader_done" :: !log;
      Bytes.get data 0) in
    let writer = Task.async pool (fun () ->
      log := "writer_write" :: !log;
      assert (Fiber.fd_write output (Bytes.of_string "z") 0 1 = 1)) in
    assert (Task.await pool reader = 'z');
    Task.await pool writer);
  assert (List.mem "reader_wait" !log);
  assert (List.mem "writer_write" !log);
  assert (List.mem "reader_done" !log);
  Fiber.fd_close output;
  Fiber.fd_close input;
  Task.teardown_pool pool

let blocking_io () =
  let pool = Task.setup_pool ~num_domains:2 () in
  let input, output = Unix.pipe () in
  let started = Atomic.make false in
  Task.run pool (fun () ->
    let reader = Task.async pool (fun () ->
      Atomic.set started true;
      let byte = Bytes.create 1 in
      assert (Unix.read input byte 0 1 = 1 && Bytes.get byte 0 = 'y');
      Domain.self ()) in
    while not (Atomic.get started) do Domain.cpu_relax () done;
    let writer = Task.async pool (fun () ->
      assert (Unix.write output (Bytes.of_string "y") 0 1 = 1);
      Domain.self ()) in
    assert (Task.await pool reader <> Task.await pool writer));
  Unix.close output;
  Unix.close input;
  Task.teardown_pool pool

let nested_await num_domains () =
  let pool = Task.setup_pool ~num_domains () in
  Task.run pool (fun () ->
    assert (Task.get_num_domains pool = num_domains + 1);
    let parent = Task.async pool (fun () ->
      let child = Task.async pool (fun () -> failwith "child failure") in
      match Task.await pool child with
      | _ -> failwith "did not rethrow child failure"
      | exception Failure msg -> assert (msg = "child failure"); 42) in
    assert (Task.await pool parent = 42));
  Task.teardown_pool pool

let pool_lifecycle_and_errors num_domains () =
  assert_invalid (fun () -> ignore (Task.setup_pool ~num_domains:(-1) ()));
  let name = Printf.sprintf "pool-%d" num_domains in
  let p1 = Task.setup_pool ~name ~num_domains () in
  let p2 = Task.setup_pool ~num_domains () in
  (match Task.lookup_pool name with
   | Some p -> assert (p == p1)
   | None -> failwith "expected named pool");
  Task.run p1 (fun () ->
    let job = Task.async p1 (fun () -> 99) in
    assert_invalid (fun () -> ignore (Task.await p2 job));
    assert (Task.await p1 job = 99));
  Task.teardown_pool p1;
  Task.teardown_pool p2;
  assert (Task.lookup_pool name = None);
  assert_invalid (fun () -> Task.teardown_pool p1);
  assert_invalid (fun () -> ignore (Task.get_num_domains p1));
  assert_invalid (fun () -> Task.run p1 (fun () -> ()));
  assert_invalid (fun () -> ignore (Task.async p1 (fun () -> ())))

let parallel_algorithms num_domains () =
  let pool = Task.setup_pool ~num_domains () in
  Task.run pool (fun () ->
    (* parallel_for empty and chunked *)
    let touched = Atomic.make 0 in
    Task.parallel_for pool ~start:5 ~finish:0 ~body:(fun _ -> Atomic.incr touched);
    assert (Atomic.get touched = 0);
    Task.parallel_for pool ~chunk_size:3 ~start:1 ~finish:20
      ~body:(fun i -> ignore (Atomic.fetch_and_add touched i));
    assert (Atomic.get touched = 210);

    (* parallel_for_reduce empty and non-empty *)
    assert (Task.parallel_for_reduce pool ~start:5 ~finish:0 ~body:(fun i -> i) ( + ) 7 = 7);
    let sum = Task.parallel_for_reduce pool ~chunk_size:4 ~start:1 ~finish:100
        ~body:(fun i -> i * 2) ( + ) 0 in
    assert (sum = 10100);

    (* parallel_scan empty, singleton, and multi-element *)
    assert (Task.parallel_scan pool ( + ) [||] = [||]);
    assert (Task.parallel_scan pool ( + ) [| 7 |] = [| 7 |]);
    let arr = Array.init 25 (fun i -> i + 1) in
    let scanned = Task.parallel_scan pool ( + ) arr in
    let expected = Array.init 25 (fun i -> (i + 1) * (i + 2) / 2) in
    assert (scanned = expected);

    (* parallel_find empty, hit, and miss *)
    assert (Task.parallel_find pool ~start:5 ~finish:0 ~body:(fun i -> Some i) = None);
    assert (Task.parallel_find pool ~chunk_size:2 ~start:1 ~finish:50
              ~body:(fun i -> if i = 37 then Some "hit" else None) = Some "hit");
    assert (Task.parallel_find pool ~chunk_size:2 ~start:1 ~finish:50
              ~body:(fun _ -> None) = None));
  Task.teardown_pool pool

let chan_tests ~concurrent () =
  assert_invalid (fun () -> ignore (Chan.make_bounded (-1)));
  let c_bounded = Chan.make_bounded 2 in
  assert (Chan.recv_poll c_bounded = None);
  assert (Chan.send_poll c_bounded 10);
  assert (Chan.send_poll c_bounded 20);
  assert (not (Chan.send_poll c_bounded 30));
  assert (Chan.recv_poll c_bounded = Some 10);
  assert (Chan.recv c_bounded = 20);
  assert (Chan.recv_poll c_bounded = None);
  if concurrent then begin
    let sync = Chan.make_bounded 0 in
    let unb = Chan.make_unbounded () in
    let d = Domain.spawn (fun () ->
      let v = Chan.recv sync in
      Chan.send unb (v * 2)) in
    Chan.send sync 21;
    assert (Chan.recv unb = 42);
    Domain.join d
  end

let () =
  if Array.length Sys.argv > 1 then begin
    nested_await 0 ();
    local_fiber_cooperation ();
    pool_lifecycle_and_errors 0 ();
    parallel_algorithms 0 ();
    chan_tests ~concurrent:false ();
    print_endline "domainslib single-thread ARC: PASS"
  end else begin
    for _ = 1 to 10 do parallel_tasks () done;
    print_endline "domainslib parallel tasks: PASS";
    cooperative_io ();
    print_endline "domainslib cooperative I/O: PASS";
    local_fiber_cooperation ();
    print_endline "domainslib local fiber cooperation: PASS";
    blocking_io ();
    print_endline "domainslib blocking I/O: PASS";
    nested_await 1 ();
    print_endline "domainslib nested hosted await: PASS";
    pool_lifecycle_and_errors 0 ();
    pool_lifecycle_and_errors 2 ();
    print_endline "domainslib lifecycle and errors: PASS";
    parallel_algorithms 0 ();
    parallel_algorithms 2 ();
    print_endline "domainslib parallel algorithms: PASS";
    chan_tests ~concurrent:true ();
    print_endline "domainslib chan: PASS"
  end
ML

"$runner" build -o "$scratch/domainslib-test"
"$runner" build --single-thread-rc -o "$scratch/domainslib-local-test"
python3 - "$scratch/domainslib-test" "$scratch/domainslib-local-test" <<'PY'
import subprocess
import sys

subprocess.run([sys.argv[1]], check=True, timeout=30)
subprocess.run([sys.argv[2], "local"], check=True, timeout=30)
PY
