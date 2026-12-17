type file_descr = Unix.file_descr

let task f =
  let promise, wake = Lwt.task () in
  let cancel = Fiber.Cancel.create () in
  Lwt.on_cancel promise (fun () -> Fiber.Cancel.cancel cancel);
  ignore
    (Fiber.spawn (fun () ->
         let result =
           try
             if Fiber.Cancel.is_cancelled cancel then raise Lwt.Canceled;
             Ok (f cancel)
           with e -> Error e
         in
         if Lwt.is_sleeping promise then Lwt.wakeup_result wake result));
  promise

let wait fd direction cancel =
  match Fiber.fd_wait ~cancel (Unix.File_descr.to_int fd) direction with
  | Ready -> ()
  | Cancelled -> raise Lwt.Canceled
  | Timed_out -> assert false

let sleep seconds =
  task (fun cancel ->
      let timeout_ms = max 0 (int_of_float (ceil (seconds *. 1000.))) in
      ignore
        (Fiber.Condition.wait ~cancel ~timeout_ms (Fiber.Condition.create ())))

let socket domain kind protocol =
  let fd = Unix.socket ~cloexec:true domain kind protocol in
  Unix.set_nonblock fd;
  fd

let connect fd addr =
  task (fun cancel ->
      try Unix.connect fd addr
      with Unix.Unix_error ((Unix.EINPROGRESS | Unix.EWOULDBLOCK), _, _) ->
        wait fd Fiber.Direction.Write cancel;
        ignore (Unix.getpeername fd))

let close fd = Lwt.wrap1 Unix.close fd
let unlink path = Lwt.wrap1 Unix.unlink path

type signal_handler_id = int * Sys.signal_behavior

let on_signal signo f = (signo, Sys.signal signo (Sys.Signal_handle f))
let disable_signal_handler (signo, previous) = Sys.set_signal signo previous
