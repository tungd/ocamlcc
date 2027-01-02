open Webs.Http
module Native = Nghttp2

let preface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"
exception Timeout

module Stream = struct
  exception Closed

  type partial = Single of string | Fragmented of Buffer.t
  module Upload = struct
    type t = {
      chunks : string Queue.t;
      body : (unit -> string option) -> Body.t;
      mutable ended : bool;
    }
    let create body = { chunks = Queue.create (); body; ended = false }
  end
  type input = Reading of partial | Complete of string | Streaming of Upload.t | Discarding | Too_large | Handled

  type t = {
    id : int;
    native : Native.t;
    writable : Fiber.Condition.t;
    cancel : Fiber.Cancel.t;
    changed : Fiber.Condition.t;
    max_body_bytes : int;
    reject : unit -> Response.t;
    mutable input : input;
    mutable pending : bool;
    send_timeout_ms : int option;
  }

  let create ~make_body ~native ~writable ~send_timeout_ms ~max_body_bytes ~reject id = {
    send_timeout_ms;
    id; native; writable; cancel = Fiber.Cancel.create (); changed = Fiber.Condition.create ();
    max_body_bytes; reject;
    input = (match make_body with
      | Some make -> Streaming (Upload.create make)
      | None -> Reading (Single ""));
    pending = false;
  }

  let close t = Fiber.Cancel.cancel t.cancel; t.input <- Handled
  let check t = if Fiber.Cancel.is_cancelled t.cancel then raise Closed
  let notify t = Fiber.Condition.signal t.writable

  let submitted t result =
    if result < 0 then raise Closed;
    notify t

  let await ?timeout_ms t =
    match Fiber.Condition.wait ?timeout_ms ~cancel:t.cancel t.changed with
    | Ready -> ()
    | Timed_out -> raise Timeout
    | Cancelled -> raise Closed

  let consume t size = submitted t (Native.consume t.native t.id size)

  let receive t chunk =
    match t.input with
    | Reading buffer ->
        let size = String.length chunk in
        let previous = match buffer with Single text -> String.length text | Fragmented b -> Buffer.length b in
        if not (CamlinternalSlice.valid previous size t.max_body_bytes) then t.input <- Too_large
        else begin
          (match buffer with
           | Single "" -> t.input <- Reading (Single chunk)
           | Single first ->
               let body = Buffer.create (previous + size) in
               Buffer.add_string body first; Buffer.add_string body chunk;
               t.input <- Reading (Fragmented body)
           | Fragmented body -> Buffer.add_string body chunk)
        end;
        consume t size;
        Fiber.Condition.signal t.changed
    | Streaming upload ->
        if chunk <> "" then Queue.add chunk upload.chunks;
        Fiber.Condition.signal t.changed
    | Discarding -> consume t (String.length chunk)
    | Complete _ | Too_large | Handled -> ()

  let end_input t =
    match t.input with
    | Reading body ->
        t.input <- Complete (match body with Single text -> text | Fragmented b -> Buffer.contents b);
        Fiber.Condition.signal t.changed
    | Streaming upload -> upload.ended <- true; Fiber.Condition.signal t.changed
    | Discarding -> t.input <- Handled
    | Complete _ | Too_large | Handled -> ()

  let rec read_body t timeout_ms =
    check t;
    match t.input with
    | Reading _ -> await ~timeout_ms t; read_body t timeout_ms
    | Complete body -> t.input <- Handled; Ok body
    | Too_large -> Error t.reject
    | Streaming _ | Discarding | Handled -> raise Closed

  let rec next_chunk t upload () =
    check t;
    match Queue.take_opt upload.Upload.chunks with
    | Some chunk ->
        (* nghttp2 credits the connection as bytes arrive and the stream as they are read. *)
        consume t (String.length chunk);
        Some chunk
    | None when upload.ended -> None
    | None -> await t; next_chunk t upload ()

  let discard_upload t upload =
    check t;
    t.input <- (if upload.Upload.ended then Handled else Discarding);
    let remaining = Queue.fold (fun bytes chunk -> bytes + String.length chunk) 0 upload.chunks in
    Queue.clear upload.chunks;
    if remaining > 0 then consume t remaining

  let drained t =
    t.pending <- false;
    Fiber.Condition.broadcast t.changed

  let respond t ~status ~headers ~has_body =
    check t;
    submitted t (Native.respond t.native t.id ((":status", string_of_int status) :: headers) ~has_body)

  let rec wait_slot t =
    check t;
    if t.pending then (await ?timeout_ms:t.send_timeout_ms t; wait_slot t)

  let submit t send =
    wait_slot t;
    submitted t (send t.native t.id);
    t.pending <- true

  let finish t =
    check t;
    submitted t (Native.finish t.native t.id)

  let reset t =
    if not (Fiber.Cancel.is_cancelled t.cancel) then begin
      ignore (Native.reset ~internal:true t.native t.id);
      notify t;
      close t
    end
end

module Output = struct
  type t = Stream.t
  let string t text =
    if text <> "" then Stream.submit t (fun h id -> Native.write h id text)
  let unsafe_borrow t address length =
    if length > 0 then begin
      Stream.submit t (fun h id -> Native.unsafe_borrow h id address length);
      (* A timeout cannot release external memory still owned by nghttp2. *)
      while t.pending do Stream.check t; Stream.await t done
    end

  let body ~cancel:_ body t =
    let module B = Bytesrw.Bytes in
    let reader = match Body.to_bytes_reader body with
      | Ok reader -> reader | Error message -> invalid_arg message in
    let rec copy () =
      (* A reader can reuse its previous slice as soon as we read again. *)
      Stream.wait_slot t;
      let slice = B.Reader.read reader in
      if not (B.Slice.is_eod slice) then begin
        Stream.submit t (fun h id ->
          Native.write_slice h id (B.Slice.bytes slice) (B.Slice.first slice) (B.Slice.length slice));
        copy ()
      end
    in copy ()
end

module Connection = struct
  type t = {
    native : Native.t;
    writable : Fiber.Condition.t;
    streams : (int, Stream.t) Hashtbl.t;
    mutable headers : (int * (string * string) list) option;
    mutable tasks : int;
    finished : Fiber.Condition.t;
    max_body_bytes : int;
    body_limit : Request.t -> int * (unit -> Response.t);
    body_timeout_ms : int;
    send_timeout_ms : int option;
    fixed : ?content_type:string -> string -> Body.t;
    stream : Request.t -> ((unit -> string option) -> Body.t) option;
    write_body : cancel:Fiber.Cancel.t -> Body.t -> Output.t -> unit;
    handler : cancel:Fiber.Cancel.t -> Request.t -> Response.t;
  }

  let response_headers headers =
    let skip = ["connection"; "transfer-encoding"; "keep-alive"; "upgrade"; "proxy-connection"] in
    Headers.fold (fun name value acc ->
      let name = Headers.Name.encode name in
      if List.mem name skip then acc
      else if name = "set-cookie" then
        List.fold_left (fun acc cookie -> (name, cookie) :: acc) acc
          (Headers.values_of_set_cookie_value value)
      else (name, value) :: acc) headers []

  let respond t (stream : Stream.t) method' response =
    let body = Response.body response in
    let status = Response.status response in
    let headers = Headers.for_connector (Response.headers response) body in
    let headers = if status = 204 || status = 304 then Headers.undef Headers.content_length headers else headers in
    let has_body = method' <> `HEAD && status <> 204 && status <> 304 && Body.content_length body <> Some 0 in
    Stream.respond stream ~status ~headers:(response_headers headers) ~has_body;
    if has_body then begin
      t.write_body ~cancel:stream.cancel body stream;
      Stream.finish stream
    end

  let handle t stream request =
    let dispatch body = t.handler ~cancel:stream.Stream.cancel (Request.with_body body request) in
    let response = match stream.input with
      | Streaming upload ->
          let response = dispatch (upload.body (Stream.next_chunk stream upload)) in
          Stream.discard_upload stream upload;
          response
      | _ ->
          match Stream.read_body stream t.body_timeout_ms with
          | Error reject -> reject ()
          | Ok content ->
              let content_type = Headers.find Headers.content_type (Request.headers request) in
              dispatch (t.fixed ?content_type content)
          | exception Timeout -> stream.input <- Handled; Response.empty 408
    in
    respond t stream (Request.method' request) response

  let decode fields =
    let pseudo name = Option.value (List.assoc_opt name fields) ~default:"" in
    let add headers (name, value) =
      if String.starts_with ~prefix:":" name then headers
      else
        let name = Headers.name name in
        if name = Headers.cookie then
          match Headers.find name headers with
          | None -> Headers.def name value headers
          | Some previous -> Headers.def name (previous ^ "; " ^ value) headers
        else Headers.add_value name value headers
    in
    let headers = List.fold_left add Headers.empty (List.rev fields) in
    let authority = pseudo ":authority" in
    let headers = if authority = "" then headers else Headers.def Headers.host authority headers in
    match Method.decode (pseudo ":method") with
    | Error _ -> Error (Response.empty 400)
    | Ok method' ->
        let scheme = if pseudo ":scheme" = "https" then `Https else `Http in
        Request.for_service_connector ~scheme ~service_path:Path.root ~version:Version.v20
          method' ~raw_path:(pseudo ":path") ~headers Body.empty

  let fields t id = match t.headers with
    | Some (previous, fields) when previous = id -> fields
    | _ -> []

  let start t id =
    let headers = fields t id in
    t.headers <- None;
    let request = try decode headers with Failure _ | Invalid_argument _ -> Error (Response.empty 400) in
    (* Classify before dispatching DATA and END from the same read. *)
    let make_body = match request with Ok r -> t.stream r | Error _ -> None in
    let max_body_bytes, reject = match request with
      | Ok r -> t.body_limit r
      | Error _ -> 0, fun () -> Response.empty 413
    in
    let stream = Stream.create ~make_body ~native:t.native
        ~writable:t.writable ~send_timeout_ms:t.send_timeout_ms
        ~max_body_bytes ~reject id in
    Hashtbl.add t.streams id stream;
    t.tasks <- t.tasks + 1;
    let finish () = t.tasks <- t.tasks - 1; Fiber.Condition.signal t.finished in
    ignore (Fiber.spawn (fun () -> Fun.protect ~finally:finish (fun () ->
      try match request with
      | Ok request -> handle t stream request
      | Error response -> respond t stream `GET response
      with
      | Stream.Closed | Timeout -> Stream.reset stream
      | exn ->
          Stream.reset stream;
          Printf.eprintf "HTTP/2 stream: %s\n%!" (Printexc.to_string exn))))

  let rec await_handlers t =
    if t.tasks > 0 then (ignore (Fiber.Condition.wait t.finished); await_handlers t)

  let dispatch t =
    let update id f = Option.iter f (Hashtbl.find_opt t.streams id) in
    List.iter (function
      | Native.Header (id, _, _) when Hashtbl.mem t.streams id -> ()
      | Header (id, name, value) -> t.headers <- Some (id, (name, value) :: fields t id)
      | Request id -> start t id
      | Data (id, chunk) ->
          update id (fun stream ->
            try Stream.receive stream chunk with Stream.Closed -> Stream.reset stream)
      | End id -> update id Stream.end_input
      | Closed id -> update id Stream.close; Hashtbl.remove t.streams id
      | Drained id -> update id Stream.drained)

end
let serve ?max_headers ?stream_window ?connection_window ?max_frame
    ?(body_timeout_ms=8000) ?send_timeout_ms ?(preface_consumed=false)
    ?drain ?write ?(fixed=Body.of_string) ?(stream=fun _ -> None)
    ?(write_body=Output.body) ?body_limit ~cancel ~max_body_bytes fd handler =
  if max_body_bytes < 0 then invalid_arg "Negative HTTP/2 body limit";
  let body_limit = match body_limit with
    | Some f -> f
    | None -> fun _ -> max_body_bytes, fun () -> Response.empty 413
  in
  let descriptor = Unix.File_descr.to_int fd in
  let direct = match write with None -> Some descriptor | Some _ -> None in
  let native = Native.create ?fd:direct ?max_headers ?stream_window ?connection_window ?max_frame Server in
  let writable = Fiber.Condition.create () in
  let t = Connection.{ native; writable; streams = Hashtbl.create 16; headers = None;
    tasks = 0; finished = Fiber.Condition.create (); max_body_bytes; body_limit; body_timeout_ms;
    send_timeout_ms; fixed; stream; write_body; handler } in
  let closing = ref false in
  let protect run =
    try run () with
    | End_of_file | Unix.Unix_error _ -> Fiber.Cancel.cancel cancel
    | exn -> Fiber.Cancel.cancel cancel; raise exn
  in
  let feed buffer count =
    Connection.dispatch t (Native.recv native buffer count);
    Fiber.Condition.signal writable
  in
  let read () =
    if preface_consumed then feed (Bytes.unsafe_of_string preface) (String.length preface);
    let buf = Bytes.create 65536 in
    let rec loop () =
      if not (Fiber.Cancel.is_cancelled cancel) then
        match Unix.read fd buf 0 (Bytes.length buf) with
        | 0 -> raise End_of_file
        | count -> feed buf count; Fiber.yield (); loop ()
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
        | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) ->
            if Fiber.fd_wait ~cancel descriptor Read = Ready then loop ()
    in loop ()
  in
  let rec send () =
    if not (Fiber.Cancel.is_cancelled cancel) then begin
      let action = match write with
        | None ->
            let blocked, events = Native.flush native in
            Connection.dispatch t events;
            if blocked then `Blocked else `Idle
        | Some write ->
            let data, events = Native.next native in
            Connection.dispatch t events;
            if data = "" then `Idle else (write ~cancel data; `More)
      in
      match action with
      | `More -> Fiber.yield (); send ()
      | `Blocked ->
          if Fiber.fd_wait ?timeout_ms:send_timeout_ms ~cancel descriptor Write = Ready
          then send () else Fiber.Cancel.cancel cancel
      | `Idle when !closing && Hashtbl.length t.streams = 0 -> Fiber.Cancel.cancel cancel
      | `Idle -> ignore (Fiber.Condition.wait ~cancel writable); send ()
    end
  in
  let observe (draining, event) = Fiber.spawn (fun () ->
    if not (Fiber.Cancel.is_cancelled draining) then ignore (Fiber.Condition.wait ~cancel event);
    if not (Fiber.Cancel.is_cancelled cancel) then begin
      closing := true;
      ignore (Native.goaway native);
      Fiber.Condition.signal writable
    end)
  in
  let sender = Fiber.spawn (fun () -> protect send) in
  let watcher = Option.map observe drain in
  let finish () =
    Fiber.Cancel.cancel cancel;
    Hashtbl.iter (fun _ stream -> Stream.close stream) t.streams;
    Fun.protect ~finally:(fun () -> Native.destroy native) (fun () ->
      Fiber.await sender;
      Option.iter Fiber.await watcher;
      Connection.await_handlers t)
  in
  Fun.protect ~finally:finish (fun () -> protect read)
