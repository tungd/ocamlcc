type mode = Input | Output

type channel = {
  fd : Unix.file_descr;
  close : unit -> unit Lwt.t;
  buf : bytes;
  mutable pos : int;
  mutable length : int;
}

type input_channel = channel
type output_channel = channel

let of_fd ?close ~mode fd =
  let release = Option.value close ~default:(fun () -> Lwt_unix.close fd) in
  let once = lazy (release ()) in
  let close () = Lazy.force once in
  {
    fd;
    close;
    buf = Bytes.create (if mode = Input then 4096 else 0);
    pos = 0;
    length = 0;
  }

let close ch = ch.close ()
let flush _ = Lwt.return_unit

let with_file ~mode path f =
  let flags =
    match mode with
    | Input -> [ Unix.O_RDONLY ]
    | Output -> [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
  in
  let ch = of_fd ~mode (Unix.openfile path flags 0o600) in
  Lwt.finalize (fun () -> f ch) ch.close

let rec transfer ch dir cancel op =
  try op () with
  | Unix.Unix_error (Unix.EINTR, _, _) -> transfer ch dir cancel op
  | Unix.Unix_error ((Unix.EWOULDBLOCK | Unix.EAGAIN), _, _) ->
      Lwt_unix.wait ch.fd dir cancel;
      transfer ch dir cancel op

let write ch s =
  let bytes = Bytes.of_string s in
  Lwt_unix.task (fun cancel ->
      let rec loop pos =
        let left = Bytes.length bytes - pos in
        if left > 0 then (
          let n =
            transfer ch Fiber.Direction.Write cancel (fun () ->
                Unix.single_write ch.fd bytes pos left)
          in
          if n = 0 then raise End_of_file;
          loop (pos + n))
      in
      loop 0)

let fill ch cancel =
  if ch.pos = ch.length then (
    let n =
      transfer ch Fiber.Direction.Read cancel (fun () ->
          Unix.read ch.fd ch.buf 0 (Bytes.length ch.buf))
    in
    ch.length <- n;
    ch.pos <- 0)

let read_line ch =
  Lwt_unix.task (fun cancel ->
      let buf = Buffer.create 80 in
      let rec loop () =
        fill ch cancel;
        if ch.length = 0 then (
          if Buffer.length buf = 0 then raise End_of_file;
          Buffer.contents buf)
        else
          let c = Bytes.get ch.buf ch.pos in
          ch.pos <- ch.pos + 1;
          if c = '\n' then (
            let n = Buffer.length buf in
            if n > 0 && Buffer.nth buf (n - 1) = '\r' then
              Buffer.truncate buf (n - 1);
            Buffer.contents buf)
          else (
            Buffer.add_char buf c;
            loop ())
      in
      loop ())

let read_some ch buf pos len cancel =
  fill ch cancel;
  let n = CamlinternalSlice.take ch.pos ch.length len in
  Bytes.blit ch.buf ch.pos buf pos n;
  ch.pos <- ch.pos + n;
  n

let read_into ch buf pos len =
  Lwt_unix.task (fun cancel ->
      if not (CamlinternalSlice.valid pos len (Bytes.length buf)) then
        invalid_arg "Lwt_io.read_into";
      if len = 0 then 0 else read_some ch buf pos len cancel)

let read_into_exactly ch buf pos len =
  Lwt_unix.task (fun cancel ->
      if not (CamlinternalSlice.valid pos len (Bytes.length buf)) then
        invalid_arg "Lwt_io.read_into_exactly";
      let rec loop pos len =
        if len > 0 then (
          let n = read_some ch buf pos len cancel in
          if n = 0 then raise End_of_file;
          loop (pos + n) (len - n))
      in
      loop pos len)

let read ch =
  Lwt_unix.task (fun cancel ->
      let output = Buffer.create 256 in
      let rec loop () =
        fill ch cancel;
        if ch.length = 0 then Buffer.contents output
        else (
          Buffer.add_subbytes output ch.buf ch.pos (ch.length - ch.pos);
          ch.pos <- ch.length;
          loop ())
      in
      loop ())
