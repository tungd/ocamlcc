type qos = User_interactive | User_initiated | Utility | Background
type queue

module Queue = struct
  external main : unit -> queue = "ocaml_dispatch_get_main_queue"
  external global : qos -> queue = "ocaml_dispatch_get_global_queue"
  external make : string -> bool -> qos -> queue = "ocaml_dispatch_queue_create"
  external release : queue -> unit = "ocaml_dispatch_queue_release"

  let create ?(label = "ocaml.dispatch") ?(concurrent = false) qos =
    let queue = make label concurrent qos in
    Gc.finalise release queue;
    queue
end

external async : queue -> (unit -> unit) -> unit = "ocaml_dispatch_async"
external enqueue_after : queue -> int64 -> (unit -> unit) -> unit =
  "ocaml_dispatch_after"

let after_ns queue delay callback =
  if Int64.compare delay 0L < 0 then invalid_arg "Dispatch.after_ns";
  enqueue_after queue delay callback

type stop_handle = {
  lock : Mutex.t;
  changed : Condition.t;
  mutable stopped : bool;
}

let stop handle =
  Mutex.protect handle.lock (fun () ->
    handle.stopped <- true;
    Condition.signal handle.changed)

let run_until_stopped setup =
  let handle =
    { lock = Mutex.create (); changed = Condition.create (); stopped = false }
  in
  setup handle;
  Mutex.protect handle.lock (fun () ->
    while not handle.stopped do
      Condition.wait handle.changed handle.lock
    done)

module Source = struct
  type t

  external make_timer :
    queue -> int64 -> int64 -> bool -> (int -> unit) -> (unit -> unit) -> t =
    "ocaml_dispatch_timer_bytecode" "ocaml_dispatch_timer"

  external make_wall_timer : queue -> int64 -> (int -> unit) -> (unit -> unit) -> t =
    "ocaml_dispatch_wall_timer"

  external make_fd :
    queue -> Unix.file_descr -> bool -> (int -> unit) -> (unit -> unit) -> t option =
    "ocaml_dispatch_fd"

  external make_vnode : queue -> Unix.file_descr -> (int -> unit) -> (unit -> unit) -> t option =
    "ocaml_dispatch_vnode"

  external make_signal :
    queue -> int -> (int -> unit) -> (unit -> unit) -> t option =
    "ocaml_dispatch_signal"

  external cancel : t -> unit = "ocaml_dispatch_source_cancel"
  external suspend : t -> unit = "ocaml_dispatch_source_suspend"
  external resume : t -> unit = "ocaml_dispatch_source_resume"
  external release : t -> unit = "ocaml_dispatch_source_release"

  let prepare operation = function
    | None -> invalid_arg operation
    | Some source ->
        Gc.finalise release source;
        source

  let read queue fd ?(on_cancel = ignore) callback =
    prepare "Dispatch.Source.read" (make_fd queue fd false callback on_cancel)

  let write queue fd ?(on_cancel = ignore) callback =
    prepare "Dispatch.Source.write" (make_fd queue fd true callback on_cancel)

  let vnode queue fd ?(on_cancel = ignore) callback =
    prepare "Dispatch.Source.vnode" (make_vnode queue fd (fun _ -> callback ()) on_cancel)

  let signal queue number ?(on_cancel = ignore) callback =
    prepare "Dispatch.Source.signal"
      (make_signal queue number callback on_cancel)

  let timer queue ~interval_ns ~leeway_ns ?(repeat = true) ?(on_cancel = ignore)
      callback =
    if Int64.compare interval_ns 0L <= 0 then invalid_arg "Dispatch.Source.timer interval";
    if Int64.compare leeway_ns 0L < 0 then invalid_arg "Dispatch.Source.timer leeway";
    let source =
      make_timer queue interval_ns leeway_ns repeat (fun _ -> callback ()) on_cancel
    in
    Gc.finalise release source;
    source
  let wall_timer queue ~at_ns ?(on_cancel = ignore) callback =
    if Int64.compare at_ns 0L <= 0 then invalid_arg "Dispatch.Source.wall_timer deadline";
    let source = make_wall_timer queue at_ns (fun _ -> callback ()) on_cancel in
    Gc.finalise release source;
    source

end

external main : unit -> 'a = "ocaml_dispatch_main"
