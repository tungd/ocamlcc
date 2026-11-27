type qos = User_interactive | User_initiated | Utility | Background
type queue

module Queue : sig
  val main : unit -> queue
  val global : qos -> queue
  val create : ?label:string -> ?concurrent:bool -> qos -> queue
end

(** Enqueue a callback on the given queue. An uncaught callback exception is
    reported to stderr. *)
val async : queue -> (unit -> unit) -> unit

(** Enqueue a callback after a nonnegative delay in nanoseconds. *)
val after_ns : queue -> int64 -> (unit -> unit) -> unit

type stop_handle

(** Call the setup function, then wait until [stop] is called on its handle.
    Work that stops the loop must run on a queue serviced while the caller
    waits. *)
val run_until_stopped : (stop_handle -> unit) -> unit

(** May be called from any queue, including during setup. *)
val stop : stop_handle -> unit

module Source : sig
  type t

  (** Watch a descriptor for readability or writability. The callback receives
      libdispatch's byte hint. The caller owns the descriptor and may close it
      once every source watching it has run its cancel handler. *)
  val read :
    queue -> Unix.file_descr -> ?on_cancel:(unit -> unit) -> (int -> unit) -> t

  val write :
    queue -> Unix.file_descr -> ?on_cancel:(unit -> unit) -> (int -> unit) -> t

  (** Watch the file associated with a descriptor. The callback runs once
      after registration and again on writes, extension, rename, deletion or
      revocation. Callers watching a path can check its identity on each
      callback. Keep the descriptor open until [on_cancel]. *)
  val vnode :
    queue -> Unix.file_descr -> ?on_cancel:(unit -> unit) -> (unit -> unit) -> t

  (** Watch an OCaml signal. Its POSIX disposition is ignored while any
      source owns it. The event handler receives the number of deliveries
      since its last callback. *)
  val signal : queue -> int -> ?on_cancel:(unit -> unit) -> (int -> unit) -> t

  (** Start a timer. A one-shot timer cancels itself after calling the
      event handler. Keep the source reachable while it is in use. *)
  val timer :
    queue ->
    interval_ns:int64 ->
    leeway_ns:int64 ->
    ?repeat:bool ->
    ?on_cancel:(unit -> unit) ->
    (unit -> unit) ->
    t

  (** One-shot timer at a positive Unix wall-clock timestamp in nanoseconds.
      Wall-clock adjustments affect when the deadline is reached. *)
  val wall_timer :
    queue -> at_ns:int64 -> ?on_cancel:(unit -> unit) -> (unit -> unit) -> t

  (** Request cancellation. [on_cancel] runs on the source queue after the
      last event handler has returned. It is safe to dispose of any resources
      used by the source from [on_cancel]. *)
  val cancel : t -> unit

  (** Repeated calls are harmless. Calls after cancellation have no effect. *)
  val suspend : t -> unit
  val resume : t -> unit
end

(** Hand the process to libdispatch. Call from the main thread. *)
val main : unit -> 'a
