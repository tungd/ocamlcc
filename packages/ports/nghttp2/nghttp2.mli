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
(*@ session = create fd max_headers max_streams stream_window connection_window max_frame role opens {session} *)
val destroy : t -> unit
(*@ r = destroy t closes {t} *)
val recv : t -> bytes -> int -> event list
(*@ r = recv t buffer count borrows {t} *)
val next : t -> string * event list
(*@ r = next t borrows {t} *)
val flush : t -> bool * event list
(*@ r = flush t borrows {t} *)
(** [true] means wait for writability before flushing again. *)

(** Submissions return a negative nghttp2 error on failure. [request] returns
    the new stream ID. [consume] releases stream credit after reading DATA.
    Connection credit is released immediately. *)
val request : t -> (string * string) list -> int
(*@ r = request t headers borrows {t} *)
val respond : t -> int -> (string * string) list -> has_body:bool -> int
(*@ r = respond t id headers has_body borrows {t} *)
val consume : t -> int -> int -> int
(*@ r = consume t id count borrows {t} *)
val write : t -> int -> string -> int
(*@ r = write t id data borrows {t} *)
(** Queue one nonempty string at a time. Wait for [Drained] before reusing
    the slot. [finish] may follow the last write immediately. *)
val write_slice : t -> int -> bytes -> int -> int -> int
(*@ r = write_slice t id data off len borrows {t} *)
(** Queue a nonempty buffer slice at offset and length. The session retains
    the buffer. Leave the slice unchanged until [Drained], [Closed] or [destroy]. *)
val unsafe_borrow : t -> int -> nativeint -> int -> int
(*@ r = unsafe_borrow t id address len borrows {t} *)
(** The caller must keep the external bytes alive and immutable until
    [Drained], [Closed] or [destroy]. *)
val finish : t -> int -> int
(*@ r = finish t id borrows {t} *)
val trailers : t -> int -> (string * string) list -> int
(*@ r = trailers t id fields borrows {t} *)
(** End with trailers after the last [Drained], instead of [finish]. *)
val reset : ?internal:bool -> t -> int -> int
(*@ r = reset internal t id borrows {t} *)
val goaway : t -> int
(*@ r = goaway t borrows {t} *)
