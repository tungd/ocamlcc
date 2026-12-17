(** Fiber-based HTTP/3 origin and optional WebTransport on one UDP socket. *)
open Webs.Http

type t
val with_listener : address:string -> port:int -> (t -> 'a) -> 'a
(** Bind an IPv4 or IPv6 literal. Port zero creates an ephemeral localhost
    certificate. On a fixed port install an identity with [use_tls] before
    serving. The listener is scoped to the callback. *)
val port : t -> int
val certificate : t -> string
(** The original localhost PEM for pinning, or the empty string on fixed ports. *)
val use_tls : t -> cert_file:string -> key_file:string -> bool
(** Install a PEM chain and key for new handshakes. A rejected identity
    leaves the previous one in place. *)

exception Timeout

module Stream : sig
  type t
  val cancel : t -> Fiber.Cancel.t
  val close : t -> unit
  val read : ?deadline:float -> t -> string option
  (** Read a chunk or EOF. The deadline is absolute Unix time in seconds. *)
  val write : t -> string -> unit
  val unsafe_borrow : t -> nativeint -> int -> unit
  (** Keep the native range readable and immutable throughout the call,
      including waits for flow control. No pointer survives the call. *)
  val enable_heartbeats : t -> unit
  (** Opt in to echoing four-byte WebTransport datagrams after authentication. *)
end

val input : Request.t -> (unit -> string option) option
(** A pull reader for requests selected by [stream_input], valid during dispatch. *)
val stream_body : content_type:string -> (Stream.t -> unit) -> Body.t
(** Produce an HTTP response synchronously with backpressure. *)

val serve :
  ?stream_input:(Request.t -> bool) ->
  ?webtransport:(Request.t -> (Stream.t -> unit) option) ->
  t -> stop:Fiber.Cancel.t -> max_body_bytes:int ->
  (cancel:Fiber.Cancel.t -> Request.t -> Response.t) -> unit
(** Each request runs in its own fiber. Fixed bodies are bounded by
    [max_body_bytes]. The application must bound its streamed uploads.
    Extended CONNECT is refused unless [webtransport] accepts the request.
    Each accepted session supports one client bidirectional stream. Return
    from its callback to close the session. Cancellation drains active tasks. *)
