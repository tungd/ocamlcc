(** One owner serializes calls on a session. Dispatch events in order after
    each call, including output calls. The transport owns sockets and TLS. *)
type t
type role = Client | Server
type event =
  | Header of int * string * string
  | Request of int
  | Data of int * string
  | End of int
  | Closed of int
  | Drained of int

(** Use [next] for memory output, or pass a borrowed nonblocking [fd] and
    use [flush] for direct writes. The defaults advertise 128 streams, 16 KiB
    headers and frames, a 256 KiB stream window and a 4 MiB connection window. *)
val create : ?fd:int -> ?max_headers:int -> ?max_streams:int -> ?stream_window:int ->
  ?connection_window:int -> ?max_frame:int -> role -> t
val destroy : t -> unit
val recv : t -> bytes -> int -> event list
val next : t -> string * event list
val flush : t -> bool * event list
(** [true] means wait for writability before flushing again. *)

(** Submissions return a negative nghttp2 error on failure. [request] returns
    the new stream ID. [consume] releases stream credit after reading DATA.
    Connection credit is released immediately. *)
val request : t -> (string * string) list -> int
val respond : t -> int -> (string * string) list -> has_body:bool -> int
val consume : t -> int -> int -> int
val write : t -> int -> string -> int
(** Queue one nonempty string at a time. Wait for [Drained] before reusing
    the slot. [finish] may follow the last write immediately. *)
val write_slice : t -> int -> bytes -> int -> int -> int
(** Queue a nonempty buffer slice at offset and length. The session retains
    the buffer. Leave the slice unchanged until [Drained], [Closed] or [destroy]. *)
val unsafe_borrow : t -> int -> nativeint -> int -> int
(** The caller must keep the external bytes alive and immutable until
    [Drained], [Closed] or [destroy]. *)
val finish : t -> int -> int
val trailers : t -> int -> (string * string) list -> int
(** End with trailers after the last [Drained], instead of [finish]. *)
val reset : ?internal:bool -> t -> int -> int
val goaway : t -> int
