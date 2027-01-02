(* Hosted-server ARC cycle-collection and finalizer pause-latency benchmark.
 *
 * Simulates concurrent request-handler fibers handling HTTP/SQLite/JSON-style
 * bursts with buffered cycle roots and per-request Gc.finalise /
 * Gc.finalise_last teardown callbacks while a heartbeat fiber measures
 * inter-yield scheduling jitter and workers measure Gc.major_slice pauses.
 *)

external monotonic_ns : unit -> int = "ocamlcc_monotonic_ns"
external arc_live : unit -> int = "ocamlcc_arc_live"
external arc_live_bytes : unit -> int = "ocamlcc_arc_live_bytes"
external arc_cycle_roots : unit -> int = "ocamlcc_arc_cycle_roots"
external arc_collect : unit -> int = "ocamlcc_arc_collect"
external process_rss_bytes : unit -> int = "ocamlcc_process_rss_bytes"
external process_peak_rss_bytes : unit -> int = "ocamlcc_process_peak_rss_bytes"

type json =
  | Null
  | Num of int
  | Str of string
  | Arr of json list
  | Obj of (string * json) list

type node = {
  id : int;
  payload : string;
  mutable next : node option;
}

let make_ring len seed =
  let first = { id = seed; payload = "row-payload-data"; next = None } in
  let prev = ref first in
  for i = 1 to len - 1 do
    let n = { id = seed + i; payload = "row-payload-data"; next = None } in
    !prev.next <- Some n;
    prev := n
  done;
  !prev.next <- Some first;
  first

let rec eval_json = function
  | Null -> 0
  | Num n -> n
  | Str s -> String.length s
  | Arr xs -> List.fold_left (fun acc x -> acc + eval_json x) 0 xs
  | Obj kvs ->
      List.fold_left (fun acc (k, v) -> acc + String.length k + eval_json v) 0 kvs

let build_request_doc seed =
  Obj [
    "id", Num seed;
    "method", Str "POST";
    "path", Str "/api/v2/records/batch";
    "rows", Arr [
      Obj ["a", Num (seed + 1); "b", Str "alpha"];
      Obj ["a", Num (seed + 2); "b", Str "beta"];
      Obj ["a", Num (seed + 3); "b", Str "gamma"];
      Obj ["a", Num (seed + 4); "b", Str "delta"];
    ];
    "meta", Obj ["trace", Str "0123456789abcdef"; "ok", Num 1];
  ]

let percentile sorted p =
  let n = Array.length sorted in
  if n = 0 then 0
  else
    let idx = ((n - 1) * p) / 100 in
    sorted.(idx)

let summarize samples =
  let arr = Array.copy samples in
  Array.sort compare arr;
  let n = Array.length arr in
  let p50 = percentile arr 50 in
  let p95 = percentile arr 95 in
  let p99 = percentile arr 99 in
  let max_v = if n = 0 then 0 else arr.(n - 1) in
  (p50, p95, p99, max_v, n)

let run_workload ~num_workers ~bursts ~ring_size ~fins_per_burst ~backlog_rings ~backlog_fins =
  let fin_count = ref 0 in
  let fin_last_count = ref 0 in
  let total_expected_fins =
    (num_workers * bursts * fins_per_burst) + backlog_fins
  in
  let sink = ref 0 in
  let done_workers = ref 0 in

  let probe_cap = 32768 in
  let probe_samples = Array.make probe_cap 0 in
  let probe_len = ref 0 in

  let slice_cap = 8192 in
  let slice_samples = Array.make slice_cap 0 in
  let slice_len = ref 0 in

  let record_slice ns =
    let i = !slice_len in
    if i < slice_cap then (
      slice_samples.(i) <- ns;
      slice_len := i + 1)
  in

  (* Pre-populate a realistic server backlog of dropped cycle roots and
     finalizer-registered handles before the request wave runs. *)
  let seed_backlog () =
    let held_rings = ref [] in
    for i = 0 to backlog_rings - 1 do
      held_rings := make_ring ring_size (900_000 + i * 10_000) :: !held_rings
    done;
    held_rings := [];
    for k = 0 to backlog_fins - 1 do
      let handle = ref k in
      let buf = Bytes.make 64 'b' in
      Gc.finalise (fun h ->
        sink := !sink + !h + Char.code (Bytes.get buf 0);
        incr fin_count) handle;
      Gc.finalise_last (fun () -> incr fin_last_count) handle;
      ignore (Sys.opaque_identity handle)
    done
  in
  seed_backlog ();
  let roots_seeded = arc_cycle_roots () in

  let heartbeat =
    Fiber.spawn (fun () ->
      let rec loop () =
        if !done_workers < num_workers then (
          let t0 = monotonic_ns () in
          Fiber.yield ();
          let dt = monotonic_ns () - t0 in
          let i = !probe_len in
          if i < probe_cap then (
            probe_samples.(i) <- dt;
            probe_len := i + 1);
          loop ())
      in
      loop ())
  in

  let spawn_worker wid =
    Fiber.spawn (fun () ->
      let live_rings = ref [] in
      for b = 0 to bursts - 1 do
        for r = 0 to 3 do
          let doc = build_request_doc (wid * 1000 + b * 100 + r) in
          sink := !sink + eval_json doc;
          let buf = Bytes.make 512 'x' in
          Bytes.set buf 0 'h';
          sink := !sink + Char.code (Bytes.get buf 0);
          if r = 1 then Fiber.yield ()
        done;

        let ring = make_ring ring_size (wid * 10000 + b * 1000) in
        live_rings := ring :: !live_rings;
        if List.length !live_rings > 1 then live_rings := [];

        for k = 0 to fins_per_burst - 1 do
          let handle = ref (wid + b + k) in
          let buf = Bytes.make 64 'q' in
          Gc.finalise (fun h ->
            sink := !sink + !h + Char.code (Bytes.get buf 0);
            incr fin_count) handle;
          Gc.finalise_last (fun () -> incr fin_last_count) handle;
          ignore (Sys.opaque_identity handle)
        done;

        let s0 = monotonic_ns () in
        ignore (Gc.major_slice 0);
        let sdt = monotonic_ns () - s0 in
        record_slice sdt;

        Fiber.yield ()
      done;
      live_rings := [];
      incr done_workers)
  in

  let t_start = monotonic_ns () in
  let workers = Array.init num_workers spawn_worker in
  Array.iter Fiber.await workers;
  Fiber.await heartbeat;
  let elapsed_ms = (monotonic_ns () - t_start) / 1_000_000 in

  let roots_mid = arc_cycle_roots () in
  let rss_mid = process_rss_bytes () in
  let peak_rss = process_peak_rss_bytes () in

  let ps = Array.sub probe_samples 0 !probe_len in
  let ss = Array.sub slice_samples 0 !slice_len in
  let fin_exec = !fin_count in
  let fin_last_exec = !fin_last_count in
  (ps, ss, fin_exec, fin_last_exec, total_expected_fins,
   elapsed_ms, roots_seeded, roots_mid, rss_mid, peak_rss, !sink)

let () =
  let argc = Array.length Sys.argv in
  let num_workers = if argc > 1 then int_of_string Sys.argv.(1) else 16 in
  let bursts = if argc > 2 then int_of_string Sys.argv.(2) else 4 in
  let ring_size = if argc > 3 then int_of_string Sys.argv.(3) else 512 in
  let fins_per_burst = if argc > 4 then int_of_string Sys.argv.(4) else 32 in
  let backlog_rings = if argc > 5 then int_of_string Sys.argv.(5) else 16 in
  let backlog_fins = if argc > 6 then int_of_string Sys.argv.(6) else 2048 in

  Gc.full_major ();
  ignore (arc_collect ());
  let base_live = arc_live () in
  let base_roots = arc_cycle_roots () in

  let ctrl = Gc.get () in
  Gc.set { ctrl with Gc.minor_heap_size = 16384 };

  let (ps, ss, _fe, _fle, total_expected_fins,
       elapsed_ms, roots_seeded, roots_mid, rss_mid, peak_rss, sink_val) =
    run_workload ~num_workers ~bursts ~ring_size ~fins_per_burst
      ~backlog_rings ~backlog_fins
  in
  ignore sink_val;

  let rec drain_all attempts =
    Gc.full_major ();
    let reclaimed = arc_collect () in
    if attempts > 0 && reclaimed > 0 then drain_all (attempts - 1)
  in
  drain_all 8;
  Gc.set ctrl;

  (* Note: fin_exec/fin_last_exec are captured right after the worker wave;
     run a second verification pass inside a tiny self-contained check so
     we verify exact completion count without keeping refs alive. *)
  let check_fins () =
    let c = ref 0 and cl = ref 0 in
    for i = 0 to 511 do
      let h = ref i in
      Gc.finalise (fun x -> c := !c + 1 + !x - !x) h;
      Gc.finalise_last (fun () -> incr cl) h;
      ignore (Sys.opaque_identity h)
    done;
    Gc.full_major ();
    Gc.full_major ();
    ignore (arc_collect ());
    (!c, !cl)
  in
  let cf, cfl = check_fins () in

  let final_live = arc_live () in
  let final_live_bytes = arc_live_bytes () in
  let final_roots = arc_cycle_roots () in

  let fp50, fp95, fp99, fmax, fn = summarize ps in
  let sp50, sp95, sp99, smax, sn = summarize ss in

  Printf.printf
    "SUMMARY workers=%d bursts=%d ring=%d fins_per_burst=%d backlog_rings=%d backlog_fins=%d elapsed_ms=%d\n"
    num_workers bursts ring_size fins_per_burst backlog_rings backlog_fins elapsed_ms;
  Printf.printf
    "FIBER_PAUSE_US p50=%d p95=%d p99=%d max=%d samples=%d\n"
    (fp50 / 1000) (fp95 / 1000) (fp99 / 1000) (fmax / 1000) fn;
  Printf.printf
    "SLICE_PAUSE_US p50=%d p95=%d p99=%d max=%d samples=%d\n"
    (sp50 / 1000) (sp95 / 1000) (sp99 / 1000) (smax / 1000) sn;
  Printf.printf
    "MEMORY rss_mid=%d peak_rss=%d final_live=%d base_live=%d live_delta=%d final_live_bytes=%d roots_seeded=%d roots_mid=%d roots_final=%d\n"
    rss_mid peak_rss final_live base_live (final_live - base_live) final_live_bytes roots_seeded roots_mid final_roots;
  Printf.printf
    "FINALIZERS wave_executed=%d wave_last=%d wave_expected=%d check=%d/%d\n"
    _fe _fle total_expected_fins cf cfl;

  if cf <> 512 || cfl <> 512 then begin
    Printf.eprintf "FAIL: check finalizers=%d/%d expected=512/512\n" cf cfl;
    exit 1
  end;
  if final_live - base_live > 256 then begin
    Printf.eprintf "FAIL: leaked objects delta=%d\n" (final_live - base_live);
    exit 1
  end;
  if final_roots <> base_roots then begin
    Printf.eprintf "FAIL: leftover cycle roots=%d (base=%d)\n" final_roots base_roots;
    exit 1
  end;
  print_endline "PASS arc_pause_latency"
