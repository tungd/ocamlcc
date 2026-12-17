let run p =
  let changed = Fiber.Condition.create () in
  Lwt.on_termination p (fun () -> Fiber.Condition.signal changed);
  let rec loop () =
    match Lwt.state p with
    | Return x -> x
    | Fail e -> raise e
    | Sleep ->
        Lwt.wakeup_paused ();
        (* Allow signal and pause callbacks to make progress while descriptors are idle. *)
        if Lwt.is_sleeping p && Lwt.paused_count () = 0 then
          ignore (Fiber.Condition.wait ~timeout_ms:50 changed);
        loop ()
  in
  loop ()
