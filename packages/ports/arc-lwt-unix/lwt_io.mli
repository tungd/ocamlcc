type channel
(** Buffered reads and unbuffered complete writes on ARC Unix descriptors. *)

type input_channel = channel
type output_channel = channel
type mode = Input | Output

val of_fd :
  ?close:(unit -> unit Lwt.t) -> mode:mode -> Lwt_unix.file_descr -> channel

val with_file : mode:mode -> string -> (channel -> 'a Lwt.t) -> 'a Lwt.t
val close : channel -> unit Lwt.t
val flush : output_channel -> unit Lwt.t
val write : output_channel -> string -> unit Lwt.t
val read : input_channel -> string Lwt.t
val read_line : input_channel -> string Lwt.t
val read_into : input_channel -> bytes -> int -> int -> int Lwt.t
(** Read at most the requested length. Both [read_into] and [read_into_exactly]
    reject an invalid destination slice with [Invalid_argument] before reading.
    A valid empty slice completes without consuming input. *)
val read_into_exactly : input_channel -> bytes -> int -> int -> unit Lwt.t
(** Fill the entire slice or fail with [End_of_file]. A short read may
    have filled a prefix of the slice before reaching end of file. *)
