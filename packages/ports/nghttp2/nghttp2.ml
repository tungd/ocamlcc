type t = { mutable handle : nativeint; direct : bool }
type role = Client | Server
(* Keep constructor order in sync with enum event_kind. *)
type event =
  | Header of int * string * string
  | Request of int
  | Data of int * string
  | End of int
  | Closed of int
  | Drained of int

external create_raw : bool -> int -> int -> int -> (int * int * int) -> nativeint = "arc_h2_create"
external destroy_raw : nativeint -> unit = "arc_h2_destroy"
external step : nativeint -> bytes option -> int -> int * string * event list = "arc_h2_step"
external submit : nativeint -> int -> (string * string) list -> bool -> int = "arc_h2_submit"
external consume_raw : nativeint -> int -> int -> int = "arc_h2_consume"
external chunk : nativeint -> int -> string -> int -> int -> int = "arc_h2_chunk"
external borrow : nativeint -> int -> nativeint -> int -> int = "arc_h2_borrow"
external finish_raw : nativeint -> int -> int = "arc_h2_finish"
external trailers_raw : nativeint -> int -> (string * string) list -> int = "arc_h2_trailers"
external reset_raw : nativeint -> int -> bool -> int = "arc_h2_reset"
external goaway_raw : nativeint -> int = "arc_h2_goaway"

let create ?fd ?(max_headers=16384) ?(max_streams=128) ?(stream_window=262144)
    ?(connection_window=4194304) ?(max_frame=16384) role =
  let direct = Option.is_some fd in
  let descriptor = Option.value ~default:(-1) fd in
  if (direct && (descriptor < 0 || descriptor > 0x7fffffff)) ||
     max_headers <= 0 || max_headers > 0x7fffffff ||
     max_streams < 0 || max_streams > 0x7fffffff ||
     connection_window < 0 || connection_window > 0x7fffffff ||
     stream_window < 0 || stream_window > 0x7fffffff || max_frame < 16384 || max_frame > 0xffffff
  then invalid_arg "Nghttp2.create";
  let handle = create_raw (role = Client) descriptor max_headers max_frame
      (max_streams, stream_window, connection_window) in
  if handle = 0n then failwith "Cannot initialize HTTP/2" else { handle; direct }

let handle t = if t.handle = 0n then invalid_arg "Closed HTTP/2 session" else t.handle
let destroy t =
  if t.handle <> 0n then (destroy_raw t.handle; t.handle <- 0n)

let recv t bytes count =
  if not (CamlinternalSlice.valid 0 count (Bytes.length bytes)) then invalid_arg "Nghttp2.recv";
  let consumed, _, events = step (handle t) (Some bytes) count in
  if consumed <> count then raise End_of_file;
  events

let output t direct =
  if t.direct <> direct then invalid_arg "Wrong HTTP/2 output mode";
  let status, bytes, events = step (handle t) None 0 in
  if status < 0 then raise End_of_file;
  status, bytes, events

let next t = let _, bytes, events = output t false in bytes, events
let flush t = let blocked, _, events = output t true in blocked <> 0, events
let request t headers = submit (handle t) 0 headers true
let respond t id headers ~has_body =
  if id <= 0 then invalid_arg "Nghttp2.respond";
  submit (handle t) id headers has_body
let consume t id n =
  if n < 0 then invalid_arg "Nghttp2.consume";
  consume_raw (handle t) id n
let write t id bytes =
  if bytes = "" then invalid_arg "Nghttp2.write";
  chunk (handle t) id bytes 0 (String.length bytes)
let write_slice t id bytes off len =
  if not (CamlinternalSlice.valid_nonempty off len (Bytes.length bytes)) then
    invalid_arg "Nghttp2.write_slice";
  chunk (handle t) id (Bytes.unsafe_to_string bytes) off len
let unsafe_borrow t id address length =
  if address = 0n || length <= 0 then invalid_arg "Nghttp2.unsafe_borrow";
  borrow (handle t) id address length
let finish t id = finish_raw (handle t) id
let trailers t id fields = trailers_raw (handle t) id fields
let reset ?(internal=false) t id = reset_raw (handle t) id internal
let goaway t = goaway_raw (handle t)
