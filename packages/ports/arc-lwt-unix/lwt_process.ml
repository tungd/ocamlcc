(* A process owns its pipe ends and exactly one waitpid. Keep the reaper
   independent from a caller cancelling a read, write or status promise. *)
open Lwt.Syntax

type command = string * string array

let shell text = ("/bin/sh", [| "sh"; "-c"; text |])

let with_child ?env ?timeout ~input ~output ~errors (program, argv) f =
  let env = Option.value env ~default:(Unix.environment ()) in
  let program = if program = "" then argv.(0) else program in
  let allocated = ref [] in
  let pipe enabled default mode =
    if not enabled then (default, None)
    else
      let r, w = Unix.pipe ~cloexec:true () in
      allocated := r :: w :: !allocated;
      let child, parent = if mode = Lwt_io.Input then (w, r) else (r, w) in
      Unix.set_nonblock parent;
      (child, Some (Lwt_io.of_fd ~mode parent))
  in
  let setup () =
    let stdin, to_child = pipe input Unix.stdin Lwt_io.Output in
    let stdout, from_child = pipe output Unix.stdout Lwt_io.Input in
    let stderr, err = pipe errors Unix.stderr Lwt_io.Input in
    let pid = Unix.create_process_env program argv env stdin stdout stderr in
    List.iter
      (fun (fd, channel) -> if Option.is_some channel then Unix.close fd)
      [ (stdin, to_child); (stdout, from_child); (stderr, err) ];
    (pid, to_child, from_child, err)
  in
  match setup () with
  | exception e ->
      List.iter
        (fun fd -> try Unix.close fd with Unix.Unix_error _ -> ())
        !allocated;
      Lwt.fail e
  | pid, stdin, stdout, stderr ->
      let deadline = Option.map (fun t -> Unix.gettimeofday () +. t) timeout in
      let kill () =
        try Unix.kill pid Sys.sigkill
        with Unix.Unix_error (Unix.ESRCH, _, _) -> ()
      in
      let rec wait () =
        match Unix.waitpid [ Unix.WNOHANG ] pid with
        | 0, _ ->
            Option.iter
              (fun t -> if Unix.gettimeofday () >= t then kill ())
              deadline;
            let* () = Lwt_unix.sleep 0.01 in
            wait ()
        | _, status -> Lwt.return status
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
      in
      let status = wait () in
      Lwt.finalize
        (fun () ->
          Lwt.catch
            (fun () -> f (Lwt.protected status) stdin stdout stderr)
            (fun exn ->
              if Lwt.is_sleeping status then kill ();
              Lwt.fail exn))
        (fun () ->
          let* () =
            Lwt_list.iter_s Lwt_io.close
              (List.filter_map Fun.id [ stdin; stdout; stderr ])
          in
          let* _ = status in
          Lwt.return_unit)

let exec ?env ?timeout cmd =
  with_child ?env ?timeout ~input:false ~output:false ~errors:false cmd
    (fun status _ _ _ -> status)

let with_process_none ?env ?timeout cmd f =
  with_child ?env ?timeout ~input:false ~output:false ~errors:false cmd
    (fun status _ _ _ ->
      f
        object
          method status = status
        end)

let with_process_full ?env ?timeout cmd f =
  with_child ?env ?timeout ~input:true ~output:true ~errors:true cmd
    (fun status stdin stdout stderr ->
      f
        object
          method status = status
          method stdin = Option.get stdin
          method stdout = Option.get stdout
          method stderr = Option.get stderr
        end)

let pread cmd =
  with_child ~input:false ~output:true ~errors:false cmd (fun _ _ stdout _ ->
      Lwt_io.read (Option.get stdout))

let pwrite cmd data =
  with_child ~input:true ~output:false ~errors:false cmd (fun _ stdin _ _ ->
      Lwt_io.write (Option.get stdin) data)
