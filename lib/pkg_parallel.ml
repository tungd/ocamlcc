let default_jobs () =
  let env =
    match Sys.getenv_opt "OCPKG_JOBS" with
    | Some s -> (match int_of_string_opt (String.trim s) with Some n when n >= 1 -> Some n | _ -> None)
    | None -> None
  in
  match env with
  | Some n -> n
  | None -> max 1 (Domain.recommended_domain_count ())

let rec retry_eintr f =
  try f () with Unix.Unix_error (Unix.EINTR, _, _) -> retry_eintr f

let close_fd fd = try Unix.close fd with Unix.Unix_error _ -> ()

let write_all fd bytes =
  let len = Bytes.length bytes in
  let rec write off =
    if off < len then
      let wrote = retry_eintr (fun () -> Unix.write fd bytes off (len - off)) in
      match Pkg_bounds.advance off wrote len with
      | Some next when next > off -> write next
      | _ -> raise (Unix.Unix_error (Unix.EIO, "write", "worker pipe"))
  in
  write 0

module Pool = struct
  type t = {
    jobs : int;
    pipe : (Unix.file_descr * Unix.file_descr) option;
  }

  let create n =
    let jobs = max 1 n in
    if jobs <= 1 || Sys.win32 then { jobs = 1; pipe = None }
    else begin
      let read_fd, write_fd = Unix.pipe ~cloexec:true () in
      try
        Unix.set_nonblock read_fd;
        write_all write_fd (Bytes.make jobs 't');
        { jobs; pipe = Some (read_fd, write_fd) }
      with exn ->
        close_fd read_fd;
        close_fd write_fd;
        raise exn
    end

  let jobs t = t.jobs

  let close t =
    match t.pipe with
    | None -> ()
    | Some (r, w) -> close_fd r; close_fd w

  let try_acquire t =
    match t.pipe with
    | None -> false
    | Some (read_fd, _) ->
        let buf = Bytes.create 1 in
        try retry_eintr (fun () -> Unix.read read_fd buf 0 1) = 1
        with Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) -> false

  let release t =
    match t.pipe with
    | None -> ()
    | Some (_, write_fd) ->
        write_all write_fd (Bytes.make 1 't')
end

type ('a, 'e) message =
  | Event of 'e
  | Done of ('a, string) result * Digest_index.delta option

let send_frame fd v =
  let payload = Marshal.to_bytes v [] in
  let len = Bytes.length payload in
  if Int64.of_int len > 0xffffffffL || len > Sys.max_string_length - 4 then
    invalid_arg "worker frame too large";
  let header = Bytes.create 4 in
  Bytes.set_int32_be header 0 (Int32.of_int len);
  write_all fd header;
  write_all fd payload

type ('a, 'e) worker = {
  id : int;
  pid : int;
  fd : Unix.file_descr;
  buf : Buffer.t;
  owns_token : bool;
  mutable outcome : (('a, string) result * Digest_index.delta option) option;
}

let drain_frames w ~on_event =
  let rec loop () =
    let avail = Buffer.length w.buf in
    if avail >= 4 then
      let length = String.get_int32_be (Buffer.sub w.buf 0 4) 0 in
      let unsigned = Int64.logand (Int64.of_int32 length) 0xffffffffL in
      if unsigned > Int64.of_int (Sys.max_string_length - 4) then
        invalid_arg "worker frame too large";
      let len = Int64.to_int unsigned in
      match Pkg_bounds.advance 4 len avail with
      | None -> ()
      | Some stop ->
        let payload = Buffer.sub w.buf 4 len in
        let rest = Buffer.sub w.buf stop (avail - stop) in
        Buffer.clear w.buf;
        Buffer.add_string w.buf rest;
        (match (Marshal.from_string payload 0 : ('a, 'e) message) with
         | Event ev -> on_event w.id ev
         | Done (res, delta) -> w.outcome <- Some (res, delta));
        loop ()
  in
  loop ()

let format_unexpected_exit = function
  | Unix.WEXITED code -> Printf.sprintf "worker process exited with status %d" code
  | Unix.WSIGNALED sig_num -> Printf.sprintf "worker process terminated by signal %d" sig_num
  | Unix.WSTOPPED sig_num -> Printf.sprintf "worker process stopped by signal %d" sig_num

let run_dag
    ?pool
    ?(held = false)
    ?index
    ?(on_start = fun _ -> ())
    ?(on_event = fun _ _ -> ())
    ?(on_done = fun _ _ -> ())
    ~deps
    ~prepare
    n =
  if n = 0 then Ok [||]
  else
    let owned_pool, pool =
      match pool with
      | Some p -> None, p
      | None -> let p = Pool.create (default_jobs ()) in Some p, p
    in
    Fun.protect ~finally:(fun () -> Option.iter Pool.close owned_pool) (fun () ->
      let dependencies i =
        let ds = List.sort_uniq Int.compare (deps i) in
        if List.exists (fun d -> d < 0 || d >= n) ds then invalid_arg "index out of bounds";
        ds
      in
      let ready = Digraph.Ready.create ~compare:Int.compare ~dependencies (List.init n Fun.id) in
      let results = Array.make n None in
      let complete i value =
        results.(i) <- Some value;
        on_done i value;
        Digraph.Ready.complete ready i
      in
      let parallel = Pool.jobs pool > 1 && not Sys.win32 in
      let active : ('a, 'e) worker list ref = ref [] in
      let caller_token_in_use = ref false in
      let error : string option ref = ref None in
      let settle id = function
        | Ok value -> complete id value
        | Error msg -> error := Some msg
      in
      let pending : (int * (('e -> unit) -> ('a, string) result)) option ref = ref None in
      let acquire_slot () =
        if held && not !caller_token_in_use then begin
          caller_token_in_use := true;
          Some false
        end else if Pool.try_acquire pool then
          Some true
        else
          None
      in
      let release_slot owns_token =
        if owns_token then Pool.release pool
        else caller_token_in_use := false
      in
      let fork_worker () =
        flush_all ();
        let buf = Buffer.create 4096 in
        let read_fd, write_fd = Unix.pipe ~cloexec:true () in
        match Unix.fork () with
        | pid -> pid, read_fd, write_fd, buf
        | exception exn ->
            close_fd read_fd;
            close_fd write_fd;
            raise exn
      in
      let spawn i fn owns_token =
        match fork_worker () with
        | exception exn ->
            release_slot owns_token;
            raise exn
        | 0, read_fd, write_fd, _ ->
            List.iter (fun w -> close_fd w.fd) !active;
            close_fd read_fd;
            Option.iter Digest_index.reset_updates index;
            let res =
              try fn (fun ev -> send_frame write_fd (Event ev))
              with exn -> Error (Printexc.to_string exn)
            in
            let delta = Option.map Digest_index.take_updates index in
            (try send_frame write_fd (Done (res, delta)) with _ -> ());
            close_fd write_fd;
            Unix._exit 0
        | pid, read_fd, write_fd, buf ->
            close_fd write_fd;
            let w =
              { id = i; pid; fd = read_fd; buf; owns_token; outcome = None }
            in
            active := w :: !active;
            on_start i
      in
      let cleanup () =
        List.iter (fun w ->
          close_fd w.fd;
          (try ignore (retry_eintr (fun () -> Unix.waitpid [] w.pid)) with Unix.Unix_error _ -> ());
          release_slot w.owns_token)
          !active;
        active := []
      in
      Fun.protect ~finally:cleanup (fun () ->
        let rec dispatch () =
          if !error = None then
            match !pending with
            | Some (i, fn) -> start_worker i fn
            | None ->
                match Digraph.Ready.take ready with
                | None -> ()
                | Some i -> prepare_job i
        and prepare_job i =
          match prepare i results with
          | Error msg -> error := Some msg
          | Ok (`Ready value) ->
              complete i value;
              dispatch ()
          | Ok (`Run fn) -> start_worker i fn
        and start_worker i fn =
          if parallel then
            match acquire_slot () with
            | None -> pending := Some (i, fn)
            | Some owns_token ->
                pending := None;
                spawn i fn owns_token;
                dispatch ()
          else begin
            on_start i;
            settle i (fn (on_event i));
            dispatch ()
          end
        in
        let scratch = Bytes.create (if parallel then 8192 else 0) in
        let rec wait_loop () =
          dispatch ();
          match !active with
          | [] -> (
              match !error with
              | Some msg -> Error msg
              | None ->
                  if !pending <> None || not (Digraph.Ready.is_empty ready) then begin
                    ignore (Unix.select [] [] [] 0.005);
                    wait_loop ()
                  end else
                    Ok (Array.map Option.get results))
          | workers ->
              let fds = List.map (fun w -> w.fd) workers in
              let readable, _, _ = retry_eintr (fun () -> Unix.select fds [] [] (-1.0)) in
              List.iter (fun fd ->
                match List.find_opt (fun w -> w.fd = fd) !active with
                | None -> ()
                | Some w ->
                    let nread =
                      try retry_eintr (fun () -> Unix.read fd scratch 0 (Bytes.length scratch))
                      with Unix.Unix_error _ -> 0
                    in
                    if nread > 0 then begin
                      Buffer.add_subbytes w.buf scratch 0 nread;
                      drain_frames w ~on_event:(fun id ev ->
                        if !error = None then on_event id ev)
                    end else begin
                      close_fd w.fd;
                      let _, status = retry_eintr (fun () -> Unix.waitpid [] w.pid) in
                      active := List.filter (fun x -> x != w) !active;
                      release_slot w.owns_token;
                      match w.outcome with
                      | Some (outcome, delta) ->
                          (match index, delta with
                           | Some idx, Some d -> Digest_index.merge_updates idx d
                           | _ -> ());
                          if !error = None then settle w.id outcome
                      | None ->
                          if !error = None then error := Some (format_unexpected_exit status)
                    end)
                readable;
              wait_loop ()
        in
        wait_loop ()))

let map
    ?pool
    ?held
    ?index
    ?on_start
    ?on_event
    ?on_done
    tasks =
  let arr = Array.of_list tasks in
  let n = Array.length arr in
  Result.map Array.to_list
    (run_dag ?pool ?held ?index ?on_start ?on_event ?on_done
       ~deps:(fun _ -> [])
       ~prepare:(fun i _ -> Ok (`Run arr.(i)))
       n)
