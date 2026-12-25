(**************************************************************************)
(*                                                                        *)
(*   Pure OCaml buffered channels (in_channel / out_channel).             *)
(*   Compiled with --nopervasives right after CamlinternalBulkOps.        *)
(*                                                                        *)
(**************************************************************************)

include CamlinternalPrimitives

external unsafe_bytes_of_string : string -> bytes = "%identity"

type 'a weak_t
external weak_create : int -> 'a weak_t = "ocamlcc_weak_create"
external weak_length : 'a weak_t -> int = "ocamlcc_weak_length"
external weak_get : 'a weak_t -> int -> 'a option = "ocamlcc_weak_get"
external weak_set : 'a weak_t -> int -> 'a option -> unit = "ocamlcc_weak_set"

external raw_fd_read : int -> bytes -> int -> int -> int = "ocamlcc_raw_fd_read"
external raw_fd_write : int -> bytes -> int -> int -> unit = "ocamlcc_raw_fd_write"
external raw_fd_lseek : int -> int64 -> int -> int64 = "ocamlcc_raw_fd_lseek"
external raw_fd_size : int -> int64 = "ocamlcc_raw_fd_size"
external raw_fd_close : int -> unit = "ocamlcc_raw_fd_close"
external raw_fd_isatty : int -> bool = "ocamlcc_raw_fd_isatty"
external stdio_flush : int -> unit = "ocamlcc_stdio_flush"

external ba_to_bytes : 'a -> int -> bytes -> int -> int -> unit = "ocamlcc_ba_to_bytes"
external ba_of_bytes_slice : 'a -> int -> bytes -> int -> int -> unit = "ocamlcc_ba_of_bytes_slice"

let bufsz = 4096

type channel = {
  fd : int;
  is_out : bool;
  is_std : bool;
  mutable unbuffered : bool;
  mutable closed : bool;
  mutable binary : bool;
  mutable cur : int;
  mutable max : int;
  buf : bytes;
  lock : Mutex.t;
}

type in_channel = channel
type out_channel = channel

type 'a mref = { mutable contents : 'a }

let out_lock = Mutex.create ()
let out_slots : channel weak_t mref = { contents = weak_create 16 }
let out_len : int mref = { contents = 0 }

let open_slot slots index =
  match weak_get slots index with
  | Some ch when ch.closed -> weak_set slots index None; None
  | entry -> entry

let register_out ch =
  Mutex.protect out_lock (fun () ->
    let slots = out_slots.contents in
    let len = out_len.contents in
    let cap = weak_length slots in
    let rec find_free i =
      if i >= len then -1
      else
        match open_slot slots i with
        | None -> i
        | Some _ -> find_free (i + 1)
    in
    let idx = find_free 0 in
    if idx >= 0 then
      weak_set slots idx (Some ch)
    else if len < cap then begin
      weak_set slots len (Some ch);
      out_len.contents <- len + 1
    end else begin
      let next = weak_create (cap * 2) in
      let rec copy i dst =
        if i >= len then dst
        else
          match open_slot slots i with
          | Some _ as entry ->
              weak_set next dst entry;
              copy (i + 1) (dst + 1)
          | None -> copy (i + 1) dst
      in
      let nlen = copy 0 0 in
      weak_set next nlen (Some ch);
      out_slots.contents <- next;
      out_len.contents <- nlen + 1
    end)

let out_channels_list () =
  Mutex.protect out_lock (fun () ->
    let slots = out_slots.contents in
    let rec collect i acc =
      if i < 0 then acc
      else match open_slot slots i with
        | None -> collect (i - 1) acc
        | Some ch -> collect (i - 1) (ch :: acc)
    in
    collect (out_len.contents - 1) [])

let make_channel fd is_out =
  {
    fd;
    is_out;
    is_std = fd >= 0 && fd <= 2;
    unbuffered = false;
    closed = false;
    binary = true;
    cur = 0;
    max = 0;
    buf = bytes_create bufsz;
    lock = Mutex.create ();
  }

let open_descriptor_in fd = make_channel fd false

let open_descriptor_out fd =
  let ch = make_channel fd true in
  register_out ch;
  ch

external register_channel_openers :
  (int -> out_channel) -> (int -> in_channel) -> unit =
  "ocamlcc_register_channel_openers"

let () = register_channel_openers open_descriptor_out open_descriptor_in

let set_channel_name (_ch : channel) (_name : string) = ()

let check_open ch = if ch.closed then raise (Sys_error "Closed channel")

(* A domain-local formatter still writes to a shared channel. Hold the
   channel lock across changes to the cursor, buffer and descriptor.
   Internal operations used under the lock must never reacquire it. *)
let flush_internal ch =
  if ch.is_out && not ch.closed then begin
    let n = ch.cur in
    if n > 0 then begin
      raw_fd_write ch.fd ch.buf 0 n;
      ch.cur <- 0
    end;
    if ch.is_std then stdio_flush ch.fd
  end

let flush ch = Mutex.protect ch.lock (fun () -> flush_internal ch)

let write_bytes ch src ofs len =
  Mutex.protect ch.lock (fun () ->
    check_open ch;
    if len > 0 then begin
      if not ch.unbuffered && CamlinternalSlice.valid ch.cur len bufsz then begin
        CamlinternalBulkOps.blit_bytes src ofs ch.buf ch.cur len;
        ch.cur <- ch.cur + len
      end else begin
        flush_internal ch;
        if len >= bufsz || ch.unbuffered then begin
          raw_fd_write ch.fd src ofs len;
          if ch.is_std then stdio_flush ch.fd
        end else begin
          CamlinternalBulkOps.blit_bytes src ofs ch.buf 0 len;
          ch.cur <- len
        end
      end
    end)

let output_char ch c =
  Mutex.protect ch.lock (fun () ->
    check_open ch;
    if not ch.unbuffered && ch.cur < bufsz then begin
      bytes_unsafe_set ch.buf ch.cur c;
      ch.cur <- ch.cur + 1
    end else begin
      flush_internal ch;
      bytes_unsafe_set ch.buf 0 c;
      ch.cur <- 1;
      if ch.unbuffered then flush_internal ch
    end)

let output_byte ch b = output_char ch (char_of_int (b land 0xff))

let unsafe_output ch src ofs len = write_bytes ch src ofs len

let unsafe_output_string ch src ofs len =
  write_bytes ch (unsafe_bytes_of_string src) ofs len

let output_int ch n =
  Mutex.protect ch.lock (fun () ->
    check_open ch;
    if ch.cur + 4 > bufsz then flush_internal ch;
    let pos = ch.cur in
    bytes_unsafe_set ch.buf pos (char_of_int ((n lsr 24) land 0xff));
    bytes_unsafe_set ch.buf (pos + 1) (char_of_int ((n lsr 16) land 0xff));
    bytes_unsafe_set ch.buf (pos + 2) (char_of_int ((n lsr 8) land 0xff));
    bytes_unsafe_set ch.buf (pos + 3) (char_of_int (n land 0xff));
    ch.cur <- pos + 4;
    if ch.unbuffered then flush_internal ch)

let refill ch =
  check_open ch;
  ch.cur <- 0;
  ch.max <- 0;
  let r = raw_fd_read ch.fd ch.buf 0 bufsz in
  ch.max <- r;
  r

let input_char ch =
  check_open ch;
  if ch.cur >= ch.max then begin
    if refill ch = 0 then raise End_of_file
  end;
  let c = bytes_unsafe_get ch.buf ch.cur in
  ch.cur <- ch.cur + 1;
  c

let input_byte ch = int_of_char (input_char ch)

let[@inline] read_buffered ch len transfer =
  if ch.cur < ch.max || refill ch <> 0 then begin
    let take = CamlinternalSlice.take ch.cur ch.max len in
    transfer ch.buf ch.cur take;
    ch.cur <- ch.cur + take;
    take
  end else 0

let unsafe_input ch dst ofs len =
  check_open ch;
  if len = 0 then 0
  else if ch.cur >= ch.max && len >= bufsz then raw_fd_read ch.fd dst ofs len
  else read_buffered ch len (fun bytes pos take ->
    CamlinternalBulkOps.blit_bytes bytes pos dst ofs take)

let input_int ch =
  let b0 = input_byte ch in
  let b1 = input_byte ch in
  let b2 = input_byte ch in
  let b3 = input_byte ch in
  let w = (b0 lsl 24) lor (b1 lsl 16) lor (b2 lsl 8) lor b3 in
  let sign = 1 lsl 31 in
  (w lxor sign) - sign

let input_scan_line ch =
  check_open ch;
  let avail = ch.max - ch.cur in
  let avail = if avail = 0 then refill ch else avail in
  if avail = 0 then 0
  else
    let rec find i =
      if i >= ch.max then -(ch.max - ch.cur)
      else if bytes_unsafe_get ch.buf i = '\n' then i - ch.cur + 1
      else find (i + 1)
    in
    find ch.cur

let seek_64 ~output ch pos =
  Mutex.protect ch.lock (fun () ->
    check_open ch;
    if output then flush_internal ch;
    ignore (raw_fd_lseek ch.fd pos 0);
    if not output then begin
      ch.cur <- 0;
      ch.max <- 0
    end)

let seek_out_64 = seek_64 ~output:true
let seek_in_64 = seek_64 ~output:false
let seek_out ch pos = seek_out_64 ch (i64_of_int pos)
let seek_in ch pos = seek_in_64 ch (i64_of_int pos)

let position ch offset =
  check_open ch;
  i64_add (raw_fd_lseek ch.fd 0L 1) (i64_of_int offset)

let pos_out_64 ch = Mutex.protect ch.lock (fun () -> position ch ch.cur)
let pos_out ch = i64_to_int (pos_out_64 ch)

let pos_in_64 ch = position ch (ch.cur - ch.max)
let pos_in ch = i64_to_int (pos_in_64 ch)

let channel_size_64 ch =
  Mutex.protect ch.lock (fun () ->
    check_open ch;
    if ch.is_out then flush_internal ch;
    raw_fd_size ch.fd)

let channel_size ch = i64_to_int (channel_size_64 ch)

let close_channel ch =
  Mutex.protect ch.lock (fun () ->
    if not ch.closed then begin
      let flush_err = try flush_internal ch; None with e -> Some e in
      let close_err =
        if not ch.is_std then
          try raw_fd_close ch.fd; None
          with e -> Some e
        else None
      in
      ch.closed <- true;
      match flush_err, close_err with
      | Some e, _ -> raise e
      | None, Some e -> raise e
      | None, None -> ()
    end)

let set_binary_mode ch mode =
  ch.binary <- mode

let is_binary_mode ch = ch.binary

let set_buffered ch mode =
  Mutex.protect ch.lock (fun () ->
    ch.unbuffered <- not mode;
    if not mode && ch.is_out && not ch.closed then flush_internal ch)

let is_buffered ch = Mutex.protect ch.lock (fun () -> not ch.unbuffered)

let isatty ch =
  if ch.closed then false else raw_fd_isatty ch.fd

let unsafe_input_bigarray ch ba bofs len =
  check_open ch;
  if len = 0 then begin
    ba_of_bytes_slice ba bofs ch.buf 0 0;
    0
  end else
    read_buffered ch len (fun bytes pos take -> ba_of_bytes_slice ba bofs bytes pos take)

let unsafe_output_bigarray ch ba bofs len =
  Mutex.protect ch.lock (fun () ->
    check_open ch;
    let rec loop ofs rem =
      if rem <= 0 then begin
        if ch.unbuffered then flush_internal ch
      end else if not ch.unbuffered && CamlinternalSlice.valid ch.cur rem bufsz then begin
        ba_to_bytes ba ofs ch.buf ch.cur rem;
        ch.cur <- ch.cur + rem
      end else begin
        flush_internal ch;
        let chunk = CamlinternalSlice.take 0 bufsz rem in
        ba_to_bytes ba ofs ch.buf 0 chunk;
        ch.cur <- chunk;
        if ch.unbuffered then flush_internal ch;
        loop (ofs + chunk) (rem - chunk)
      end
    in
    loop bofs len)
