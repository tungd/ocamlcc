external collect_cycles : unit -> int = "ocamlcc_arc_collect"

let test_serial_queue () =
  let queue = Dispatch.Queue.create ~label:"ocamlcc.dispatch.smoke" User_initiated in
  let values = ref [] in
  Dispatch.run_until_stopped (fun stop ->
    Dispatch.async queue (fun () -> values := 1 :: !values);
    Dispatch.async queue (fun () -> values := 2 :: !values);
    Dispatch.after_ns queue 1_000_000L (fun () ->
      values := 3 :: !values;
      Dispatch.stop stop));
  assert (List.rev !values = [1; 2; 3])

let test_timers () =
  let queue = Dispatch.Queue.create Utility in
  let fired = Atomic.make 0 in
  let cancelled = Atomic.make 0 in
  let timer = ref None in
  Dispatch.run_until_stopped (fun stop ->
    timer := Some (Dispatch.Source.timer queue
      ~interval_ns:1_000_000L ~leeway_ns:1_000_000L ~repeat:false
      ~on_cancel:(fun () ->
        Atomic.incr cancelled;
        Dispatch.stop stop)
      (fun () -> Atomic.incr fired)));
  assert (Atomic.get fired = 1);
  assert (Atomic.get cancelled = 1);
  Option.iter Dispatch.Source.cancel !timer;

  Dispatch.run_until_stopped (fun stop ->
    let source = Dispatch.Source.timer queue
      ~interval_ns:1_000_000_000L ~leeway_ns:0L
      ~on_cancel:(fun () -> Dispatch.stop stop)
      (fun () -> Atomic.incr fired)
    in
    Dispatch.Source.suspend source;
    Dispatch.Source.suspend source;
    Dispatch.Source.cancel source;
    Dispatch.Source.resume source;
    Dispatch.Source.cancel source);
  assert (Atomic.get fired = 1)

let test_wall_timer () =
  let queue = Dispatch.Queue.create Utility in
  let deadline = Unix.gettimeofday () +. 0.03 in
  let at_ns = Int64.of_float (deadline *. 1e9) in
  let fired = ref None in
  let timer = ref None in
  Dispatch.run_until_stopped (fun stop ->
      timer := Some (Dispatch.Source.wall_timer queue ~at_ns
        ~on_cancel:(fun () -> Dispatch.stop stop)
        (fun () -> fired := Some (Unix.gettimeofday ()))));
  assert (Option.get !fired >= deadline -. 0.001);
  Option.iter Dispatch.Source.cancel !timer

let test_vnode () =
  let path = Filename.temp_file "dispatch-vnode" ".log" in
  let fd = Unix.openfile path [Unix.O_RDWR; Unix.O_CLOEXEC] 0 in
  let queue = Dispatch.Queue.create Utility in
  let source = ref None in
  let seen = ref false in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
      Dispatch.run_until_stopped (fun stop ->
          Dispatch.async queue (fun () ->
            source := Some (Dispatch.Source.vnode queue fd
              ~on_cancel:(fun () -> Unix.close fd; Dispatch.stop stop)
              (fun () ->
                if (Unix.stat path).Unix.st_size = 0 then
                  ignore (Unix.single_write_substring fd "x" 0 1)
                else begin
                  seen := true;
                  Option.iter Dispatch.Source.cancel !source
                end)));
          Dispatch.after_ns queue 2_000_000_000L (fun () ->
              Option.iter Dispatch.Source.cancel !source));
      assert !seen)

let test_pipe () =
  let input, output = Unix.pipe () in
  let queue = Dispatch.Queue.create Utility in
  let reader = ref None in
  let writer = ref None in
  let received = Bytes.create 4 in
  let transfer = ref (0, 0) in
  let cancelled = ref 0 in
  let close stop fd () =
    Unix.close fd;
    incr cancelled;
    if !cancelled = 2 then Dispatch.stop stop
  in
  Dispatch.run_until_stopped (fun stop ->
    Dispatch.async queue (fun () ->
      reader := Some (Dispatch.Source.read queue input
        ~on_cancel:(close stop input)
        (fun available ->
          transfer := available, Unix.read input received 0 4;
          Option.iter Dispatch.Source.cancel !reader));
      writer := Some (Dispatch.Source.write queue output
        ~on_cancel:(close stop output)
        (fun _ ->
          ignore (Unix.single_write_substring output "ping" 0 4);
          Option.iter Dispatch.Source.cancel !writer))));
  let available, length = !transfer in
  assert (available >= 4 && length = 4 && Bytes.to_string received = "ping");
  assert (!cancelled = 2)

let test_signals () =
  let queue = Dispatch.Queue.create Utility in
  let sigusr1 = ref 0 in
  let sigwinch = ref 0 in
  let sources = ref [] in
  let cancelled = ref 0 in
  Dispatch.run_until_stopped (fun stop ->
    Dispatch.async queue (fun () ->
      let on_cancel () =
        incr cancelled;
        if !cancelled = 2 then Dispatch.stop stop
      in
      let user = Dispatch.Source.signal queue Sys.sigusr1 ~on_cancel
          (fun count -> sigusr1 := !sigusr1 + count) in
      let resize = Dispatch.Source.signal queue Sys.sigwinch ~on_cancel
          (fun count -> sigwinch := !sigwinch + count) in
      let pid = Unix.getpid () in
      let send () =
        if !sigusr1 > 0 && !sigwinch > 0 then
          List.iter Dispatch.Source.cancel !sources
        else begin
          if !sigusr1 = 0 then Unix.kill pid Sys.sigusr1;
          if !sigwinch = 0 then Unix.kill pid Sys.sigwinch
        end
      in
      let sender = Dispatch.Source.timer queue
          ~interval_ns:10_000_000L ~leeway_ns:0L send in
      sources := [ sender; user; resize ]));
  assert (!sigusr1 > 0 && !sigwinch > 0 && !cancelled = 2)

let[@inline never] submit_captured_value queue weak =
  let captured = ref 42 in
  Weak.set weak 0 (Some captured);
  Dispatch.async queue (fun () -> assert (!captured = 42))

let test_completed_callback_releases_capture () =
  let queue = Dispatch.Queue.create Utility in
  let weak = Weak.create 1 in
  Dispatch.run_until_stopped (fun stop ->
    submit_captured_value queue weak;
    Dispatch.async queue (fun () -> Dispatch.stop stop));
  assert (Weak.get weak 0 = None)

let[@inline never] captured_timer queue weak on_cancel =
  let captured = Atomic.make 42 in
  Weak.set weak 0 (Some captured);
  Dispatch.Source.timer queue ~interval_ns:1_000_000_000L ~leeway_ns:0L
    ~on_cancel (fun () -> ignore (Atomic.get captured))

let test_cancel_releases_capture () =
  let queue = Dispatch.Queue.create Utility in
  let weak = Weak.create 1 in
  Dispatch.run_until_stopped (fun stop ->
    let source = captured_timer queue weak (fun () -> Dispatch.stop stop) in
    Dispatch.Source.cancel source);
  assert (Weak.get weak 0 = None)

let () =
  test_serial_queue ();
  test_timers ();
  test_wall_timer ();
  test_vnode ();
  test_pipe ();
  test_signals ();
  test_completed_callback_releases_capture ();
  test_cancel_releases_capture ();
  print_endline "dispatch queues, timers, pipe readiness, signals, and cancellation: PASS"

let () =
  let queue = Dispatch.Queue.global Utility in
  let main = Dispatch.Queue.main () in
  Dispatch.async queue (fun () ->
    Dispatch.async main (fun () ->
      ignore (collect_cycles ());
      print_endline "dispatch cross-queue main callback: PASS";
      exit 0));
  Dispatch.main ()
