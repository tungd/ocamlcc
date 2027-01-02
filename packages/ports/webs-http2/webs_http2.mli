open Webs.Http

val preface : string

module Output : sig
  type t
  val string : t -> string -> unit
  val unsafe_borrow : t -> nativeint -> int -> unit
  (** The caller must hold the immutable memory through the call. This waits
      for the stream to drain, including when flow control stalls. *)
end

val serve :
  ?max_headers:int -> ?stream_window:int -> ?connection_window:int -> ?max_frame:int ->
  ?body_timeout_ms:int -> ?send_timeout_ms:int ->
  ?preface_consumed:bool -> ?drain:(Fiber.Cancel.t * Fiber.Condition.t) ->
  ?write:(cancel:Fiber.Cancel.t -> string -> unit) ->
  ?fixed:(?content_type:string -> string -> Body.t) ->
  ?stream:(Request.t -> ((unit -> string option) -> Body.t) option) ->
  ?write_body:(cancel:Fiber.Cancel.t -> Body.t -> Output.t -> unit) ->
  ?body_limit:(Request.t -> int * (unit -> Response.t)) ->
  cancel:Fiber.Cancel.t -> max_body_bytes:int -> Unix.file_descr ->
  (cancel:Fiber.Cancel.t -> Request.t -> Response.t) -> unit
(** Serve one borrowed nonblocking socket. The caller handles SIGPIPE or
    supplies [write] to write complete encoded buffers. The connection
    owns [cancel] and cancels it on shutdown. For graceful shutdown cancel
    the separate drain token and broadcast its condition to send GOAWAY.

    [body_limit] optionally selects a per-request body limit and lazy
    rejection response from decoded request headers before DATA arrives.
    [stream] selects requests to deliver incrementally before EOF. The
    handler enforces their limits and reads chunks only during dispatch.
    Other requests use [body_limit] or [max_body_bytes]. Custom output is
    synchronous and scoped to [write_body]. *)
