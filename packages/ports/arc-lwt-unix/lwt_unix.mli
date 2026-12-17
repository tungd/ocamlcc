type file_descr = Unix.file_descr
(** Fiber-backed POSIX operations used by Testcontainers. *)

type signal_handler_id

val socket : Unix.socket_domain -> Unix.socket_type -> int -> file_descr
val connect : file_descr -> Unix.sockaddr -> unit Lwt.t
val close : file_descr -> unit Lwt.t
val unlink : string -> unit Lwt.t
val sleep : float -> unit Lwt.t
val on_signal : int -> (int -> unit) -> signal_handler_id
val disable_signal_handler : signal_handler_id -> unit

val task : (Fiber.Cancel.t -> 'a) -> 'a Lwt.t
(** Internal bridge for cancellable channel operations. *)

val wait : file_descr -> Fiber.Direction.t -> Fiber.Cancel.t -> unit
