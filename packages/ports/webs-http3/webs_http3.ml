open Webs.Http

(* All callbacks run inside [step]. A request or a WebTransport channel owns
   a fiber and pulls from the QUIC stream as its consumer is ready. *)
type event =
  | Request of int * (string * string) list
  | Channel of int * int
  | Ready of int
  | Closed of int

external create : string -> int -> nativeint = "arc_h3_create"
external replace_tls : nativeint -> string -> string -> bool = "arc_h3_replace_tls"
external destroy : nativeint -> unit = "arc_h3_destroy"
external local_port : nativeint -> int = "arc_h3_port"
external local_certificate : nativeint -> string = "arc_h3_certificate"
external descriptor : nativeint -> int = "arc_h3_fd"
external step : nativeint -> int * event list = "arc_h3_step"
external finish : nativeint -> int -> unit = "arc_h3_close"
external authorize : nativeint -> int -> unit = "arc_h3_authenticate"
external headers : nativeint -> int -> (string * string) list -> bool -> bool = "arc_h3_headers"
external receive : nativeint -> int -> bytes -> int = "arc_h3_read"
external send : nativeint -> int -> string -> nativeint -> (int * int) -> int = "arc_h3_write"

exception Timeout

type t = {
  mutable handle : nativeint;
  mutable interrupt : Fiber.Cancel.t;
  buffer : bytes;
  mutable ready : bool;
  mutable serving : bool;
}

let native t =
  if t.handle = 0n then invalid_arg "Closed HTTP/3 listener";
  t.handle

let with_listener ~address ~port use =
  if port < 0 || port > 65535 then invalid_arg "Invalid HTTP/3 port";
  let handle = create address port in
  if handle = 0n then failwith (Printf.sprintf "Could not start HTTP/3 on %s port %d" address port);
  let t = {handle; interrupt = Fiber.Cancel.create (); buffer = Bytes.create 65536;
           ready = port = 0; serving = false} in
  Fun.protect ~finally:(fun () ->
    t.handle <- 0n;
    Fiber.Cancel.cancel t.interrupt;
    destroy handle) (fun () -> use t)

let use_tls t ~cert_file ~key_file =
  let installed = replace_tls (native t) cert_file key_file in
  if installed then t.ready <- true;
  installed

let port t = local_port (native t)
let certificate t = local_certificate (native t)

module Stream = struct
  type listener = t
  type t = {
    server : listener;
    id : int;
    cancel : Fiber.Cancel.t;
    changed : Fiber.Condition.t;
    mutable channel : (t -> unit) option;
    mutable child : t option;
    parent : t option;
  }

  let cancel t = t.cancel
  let wake t = Fiber.Cancel.cancel t.server.interrupt
  let closed t = Fiber.Cancel.is_cancelled t.cancel || t.server.handle = 0n
  let check t = if closed t then raise End_of_file

  let close t =
    if not (Fiber.Cancel.is_cancelled t.cancel) then begin
      Fiber.Cancel.cancel t.cancel;
      if t.server.handle <> 0n then finish t.server.handle t.id;
      wake t
    end

  let enable_heartbeats t =
    check t;
    Option.iter (fun parent -> authorize t.server.handle parent.id) t.parent

  let wait ?deadline t =
    let timeout_ms = Option.map (fun limit ->
      let remaining = limit -. Unix.gettimeofday () in
      if remaining <= 0. then raise Timeout;
      int_of_float (ceil (remaining *. 1000.))) deadline in
    match Fiber.Condition.wait ?timeout_ms ~cancel:t.cancel t.changed with
    | Ready -> ()
    | Timed_out -> raise Timeout
    | Cancelled -> raise End_of_file

  let rec read ?deadline t =
    check t;
    let buffer = t.server.buffer in
    match receive t.server.handle t.id buffer with
    | -1 -> wait ?deadline t; read ?deadline t
    | 0 -> None
    | n when n > 0 -> wake t; Some (Bytes.sub_string buffer 0 n)
    | _ -> raise End_of_file

  let push t text pointer length =
    let rec push offset =
      check t;
      if offset < length then begin
        let n = send t.server.handle t.id text pointer (offset, length - offset) in
        if not (CamlinternalSlice.valid offset n length) then raise End_of_file;
        wake t;
        let next = offset + n in
        if next < length then begin
          wait ~deadline:(Unix.gettimeofday () +. 8.) t;
          push next
        end
      end
    in
    push 0

  let send_headers ?(upgrade=false) t status fields =
    check t;
    if not (headers t.server.handle t.id ((":status", string_of_int status) :: fields) upgrade)
    then raise End_of_file;
    wake t

  let write t text = push t text 0n (String.length text)

  let unsafe_borrow t address length =
    if length < 0 || (length > 0 && address = 0n) then invalid_arg "Invalid HTTP/3 buffer";
    push t "" address length
end

type Body.custom_content +=
  | Input of (unit -> string option)
  | Output of (Stream.t -> unit)

let input request =
  match Body.content (Request.body request) with
  | Custom (Input next) -> Some next
  | _ -> None

let stream_body ~content_type produce =
  Body.of_custom_content ~content_type (Output produce)

let write_body t body =
  let put (bytes, first, length) =
    if length > 0 then
      Stream.write t (if first = 0 && length = Bytes.length bytes then Bytes.unsafe_to_string bytes
                      else Bytes.sub_string bytes first length)
  in
  match Body.content body with
  | Empty -> ()
  | Byte_writer write -> write (Option.iter put)
  | Bytes_reader reader ->
      let open Bytesrw.Bytes in
      let rec copy () =
        let slice = Reader.read reader in
        if not (Slice.is_eod slice) then begin
          put (Slice.bytes slice, Slice.first slice, Slice.length slice);
          copy ()
        end
      in copy ()
  | Custom (Output produce) -> produce t
  | Custom _ -> invalid_arg "Unsupported HTTP/3 response body"

let respond t method' response =
  let body = Response.body response and status = Response.status response in
  let headers = Headers.for_connector (Response.headers response) body in
  let headers = if status = 204 || status = 304 then Headers.undef Headers.content_length headers else headers in
  let fields = Headers.fold (fun name value acc ->
    match Headers.Name.encode name with
    | "connection" | "transfer-encoding" | "keep-alive" | "upgrade" | "proxy-connection" -> acc
    | "set-cookie" ->
        List.fold_left (fun acc v -> ("set-cookie", v) :: acc) acc (Headers.values_of_set_cookie_value value)
    | name -> (name, value) :: acc) headers [] in
  Stream.send_headers t status fields;
  if method' <> `HEAD && status <> 204 && status <> 304 then
    write_body t body

let decode fields =
  let field name = Option.value (List.assoc_opt name fields) ~default:"" in
  let add headers (name, value) =
    if String.starts_with ~prefix:":" name then headers else
    let key = Headers.name name in
    if key = Headers.cookie then
      match Headers.find key headers with
      | Some old -> Headers.def key (old ^ "; " ^ value) headers
      | None -> Headers.def key value headers
    else Headers.add_value key value headers
  in
  let headers = List.fold_left add Headers.empty fields in
  let headers = Headers.def Headers.host (field ":authority") headers in
  match Method.decode (field ":method") with
  | Error _ -> Error (Response.empty 400)
  | Ok method' ->
      let scheme = if field ":scheme" = "https" then `Https else `Http in
      Request.for_service_connector ~scheme ~service_path:Path.root ~version:Version.v30
        method' ~raw_path:(field ":path") ~headers Body.empty

let body ~stream_input ~max_body_bytes t request =
  let content_type = Headers.find Headers.content_type (Request.headers request) in
  if stream_input request then
    Ok (Body.of_custom_content ?content_type (Input (fun () -> Stream.read t)))
  else
    let deadline = Unix.gettimeofday () +. 30. in
    let b = Buffer.create 256 in
    let rec collect () =
      match Stream.read ~deadline t with
      | None -> Ok (Body.of_string ?content_type (Buffer.contents b))
      | Some chunk when not (CamlinternalSlice.valid (Buffer.length b) (String.length chunk) max_body_bytes) ->
          Error 413
      | Some chunk -> Buffer.add_string b chunk; collect ()
      | exception Timeout -> Error 408
    in collect ()

let serve ?(stream_input=fun _ -> false) ?(webtransport=fun _ -> None)
    server ~stop ~max_body_bytes handle =
  let open Stream in
  let fd = descriptor (native server) in
  if max_body_bytes < 0 then invalid_arg "Negative HTTP/3 body limit";
  if not server.ready then invalid_arg "Missing HTTP/3 TLS identity";
  if server.serving then invalid_arg "HTTP/3 listener is already serving";
  let streams = Hashtbl.create 16 and tasks = Hashtbl.create 16 in
  let start ?parent id run =
    let t = {server; id; parent; child = None; channel = None; cancel = Fiber.Cancel.create (); changed = Fiber.Condition.create ()} in
    Hashtbl.add streams id t;
    Option.iter (fun p -> p.child <- Some t; Fiber.Condition.broadcast p.changed) parent;
    let cleanup () =
      close t;
      Option.iter close t.child;
      t.child <- None;
      Option.iter close parent;
      Hashtbl.remove streams id;
      Hashtbl.remove tasks id in
    let task = Fiber.spawn (fun () -> Fun.protect ~finally:cleanup (fun () ->
      try run t with
      | End_of_file | Timeout | Unix.Unix_error _ -> ()
      | Failure reason | Invalid_argument reason -> Printf.eprintf "HTTP/3: %s\n%!" reason)) in
    Hashtbl.add tasks id task
  in
  let request fields t =
    let request = try decode fields with Invalid_argument _ | Failure _ -> Error (Response.empty 400) in
    match request with
    | Error response -> respond t `GET response
    | Ok request when Request.method' request = `CONNECT ->
        let handler = if List.assoc_opt ":protocol" fields = Some "webtransport"
          then webtransport request else None in
        (match handler with
        | None -> send_headers t 403 []
        | Some _ ->
          t.channel <- handler;
          send_headers ~upgrade:true t 200 ["sec-webtransport-http3-draft", "draft02"];
          let until = Unix.gettimeofday () +. 5. in
          let rec control () =
            if Option.is_none t.child then (wait ~deadline:until t; control ())
            (* Extended CONNECT can carry session capsules while the bidirectional
               stream is active. Only FIN or reset ends the control stream. *)
            else match read t with None -> () | Some _ -> control ()
          in control ())
    | Ok request ->
        let response = match body ~stream_input ~max_body_bytes t request with
          | Ok body -> handle ~cancel:t.cancel (Request.with_body body request)
          | Error status -> Response.empty status in
        respond t (Request.method' request) response
  in
  let dispatch = function
    | Request (id, fields) -> start id (request fields)
    | Channel (id, session) ->
        (match Hashtbl.find_opt streams session with
        | Some ({channel = Some run; _} as parent) when not (closed parent) ->
            parent.channel <- None;
            start ~parent id run
        | _ -> finish server.handle id)
    | Ready id -> Option.iter (fun t -> Fiber.Condition.broadcast t.changed) (Hashtbl.find_opt streams id)
    | Closed id -> Option.iter (fun t -> Fiber.Cancel.cancel t.cancel) (Hashtbl.find_opt streams id)
  in
  server.serving <- true;
  Fun.protect ~finally:(fun () ->
    Hashtbl.iter (fun _ t -> close t) streams;
    List.iter Fiber.await (Hashtbl.to_seq_values tasks |> List.of_seq);
    server.serving <- false) (fun () ->
    while server.handle <> 0n && not (Fiber.Cancel.is_cancelled stop) do
      server.interrupt <- Fiber.Cancel.create ();
      let delay, events = step server.handle in
      List.iter dispatch events;
      if delay <= 0 then Fiber.yield ()
      else ignore (Fiber.fd_wait ~timeout_ms:delay ~cancel:server.interrupt fd Read)
    done)
