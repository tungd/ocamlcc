let read_file path = In_channel.with_open_bin path In_channel.input_all

let memoized table key compute =
  match Hashtbl.find_opt table key with
  | Some value -> value
  | None ->
      let value = compute () in
      Hashtbl.replace table key value;
      value

let c_identifier name =
  if name = "" then "_" else
    String.map (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> c
      | _ -> '_') name

let resolve_relative ~root path =
  if Filename.is_relative path then Filename.concat root path else path

let absolute_path path =
  if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path

let write_file path data =
  let out = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr out) (fun () ->
      output_string out data;
      close_out out)

let replace_file ?mode path data =
  let tmp, out =
    Filename.open_temp_file ~mode:[Open_binary] ~perms:0o666
      ~temp_dir:(Filename.dirname path)
      (Printf.sprintf ".ocamlcc-%d-" (Unix.getpid ())) ".tmp"
  in
  Fun.protect
    ~finally:(fun () ->
      close_out_noerr out;
      try Unix.unlink tmp with Unix.Unix_error (Unix.ENOENT, _, _) -> ())
    (fun () ->
      output_string out data;
      close_out out;
      Option.iter (Unix.chmod tmp) mode;
      Sys.rename tmp path)

let write_atomic path data = replace_file path data

let write_if_changed path data =
  match Unix.lstat path with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> write_atomic path data
  | { Unix.st_kind = Unix.S_REG; st_perm; _ } ->
      if read_file path <> data then replace_file ~mode:st_perm path data
  | _ -> write_atomic path data

external raw_clone_file : string -> string -> (bool, string) result = "ocpkg_clone_file"

let clone_file ~src ~dst =
  let st = Unix.stat src in
  let dir = Filename.temp_dir ~temp_dir:(Filename.dirname dst) ".ocamlcc-clone-" "" in
  let tmp = Filename.concat dir "item" in
  let renamed = ref false in
  Fun.protect
    ~finally:(fun () ->
      (if not !renamed then try Unix.unlink tmp with Unix.Unix_error _ -> ());
      try Unix.rmdir dir with Unix.Unix_error _ -> ())
    (fun () ->
      match raw_clone_file src tmp with
      | Ok true ->
          Unix.chmod tmp st.Unix.st_perm;
          Sys.rename tmp dst;
          renamed := true
      | Ok false ->
          let ic = open_in_bin src in
          Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
            let fd =
              Unix.openfile tmp [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC]
                st.Unix.st_perm
            in
            let oc = Unix.out_channel_of_descr fd in
            Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
              let buf = Bytes.create 65536 in
              let rec copy () =
                match input ic buf 0 (Bytes.length buf) with
                | 0 -> ()
                | n -> output oc buf 0 n; copy ()
              in
              copy ()));
          Unix.chmod tmp st.Unix.st_perm;
          Sys.rename tmp dst;
          renamed := true
      | Error msg -> raise (Sys_error msg))

let rec mkdir_p dir =
  if dir <> "" && dir <> "." && not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Sys.mkdir dir 0o755 with Sys_error _ -> ()
  end

let rec rm_rf path =
  match Unix.lstat path with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()
  | { Unix.st_kind = Unix.S_DIR; _ } ->
      Array.iter (fun e -> rm_rf (Filename.concat path e)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Unix.unlink path

let with_file_lock ?(mode = Unix.F_LOCK) path f =
  let fd = Unix.openfile path [Unix.O_RDWR; Unix.O_CREAT; Unix.O_CLOEXEC] 0o600 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
    Unix.lockf fd mode 0;
    f ())

let with_temp_dir ?temp_dir prefix f =
  let path = Filename.temp_dir ?temp_dir prefix "" in
  Fun.protect ~finally:(fun () -> rm_rf path) (fun () -> f path)

let unix_error code op path =
  Printf.sprintf "%s %s: %s" op path (Unix.error_message code)

let io_result f =
  try f () with
  | Sys_error msg -> Error msg
  | Unix.Unix_error (code, op, path) -> Error (unix_error code op path)

let capture_process ?env prog args stream =
  let read_fd, write_fd = Unix.pipe ~cloexec:true () in
  let stdout, stderr =
    match stream with
    | `Stdout -> (write_fd, Unix.stderr)
    | `Stderr stdout_fd -> (stdout_fd, write_fd)
  in
  let channel = Unix.in_channel_of_descr read_fd in
  Fun.protect ~finally:(fun () -> close_in_noerr channel) (fun () ->
      match
        Fun.protect ~finally:(fun () -> Unix.close write_fd) (fun () ->
            let argv = Array.of_list (prog :: args) in
            match env with
            | None -> Unix.create_process prog argv Unix.stdin stdout stderr
            | Some env -> Unix.create_process_env prog argv env Unix.stdin stdout stderr)
      with
      | exception Unix.Unix_error (err, _, _) ->
          Error (Printf.sprintf "cannot start command `%s`: %s" prog (Unix.error_message err))
      | pid ->
          let output = In_channel.input_all channel in
          let _, status = Unix.waitpid [] pid in
          Ok (status, String.trim output))

let run_cmd ~verbose ?stdout_file ?env prog args =
  if verbose then
    Printf.eprintf "+ %s %s\n%!" prog (String.concat " " args);
  let run stdout_fd = capture_process ?env prog args (`Stderr stdout_fd) in
  let result =
    match stdout_file with
    | None -> run Unix.stdout
    | Some path ->
        let fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o644 in
        Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> run fd)
  in
  let diagnostic = function "" -> "" | stderr -> ": " ^ stderr in
  match result with
  | Error _ as error -> error
  | Ok (Unix.WEXITED 0, _) -> Ok ()
  | Ok (Unix.WEXITED c, msg) ->
      Error (Printf.sprintf "command `%s` exited with %d%s" prog c (diagnostic msg))
  | Ok ((Unix.WSIGNALED s | Unix.WSTOPPED s), msg) ->
      Error (Printf.sprintf "command `%s` terminated by signal %d%s" prog s (diagnostic msg))

let capture_cmd prog args =
  match capture_process prog args `Stdout with
  | Error _ as error -> error
  | Ok (Unix.WEXITED 0, output) -> Ok output
  | Ok _ -> Error (Printf.sprintf "command `%s` failed" prog)

let find_in_path exe =
  let path_var = try Sys.getenv "PATH" with Not_found -> "" in
  let dirs = String.split_on_char ':' path_var in
  List.find_map
    (fun d ->
      let p = Filename.concat d exe in
      if Sys.file_exists p && not (Sys.is_directory p) then Some p else None)
    dirs

let executable_path () =
  let exe = Sys.executable_name in
  if Filename.is_implicit exe then Option.value (find_in_path exe) ~default:exe else exe

let realpath_or_self path =
  try Unix.realpath path with Unix.Unix_error _ -> path

let files_with_extensions directory extensions =
  if not (Sys.file_exists directory && Sys.is_directory directory) then []
  else
    Sys.readdir directory |> Array.to_list
    |> List.filter (fun name -> List.exists (Filename.check_suffix name) extensions)
    |> List.sort String.compare |> List.map (Filename.concat directory)

module Result_syntax = Result.Syntax
module Option_syntax = Option.Syntax

module Result_list = struct
  open Result.Syntax

  let rec fold_left f acc = function
    | [] -> Ok acc
    | next :: rest ->
        let* acc = f acc next in
        fold_left f acc rest

  let iter f = fold_left (fun () -> f) ()

  let map f values =
    let+ reversed = fold_left (fun acc value ->
      let+ result = f value in result :: acc) [] values in
    List.rev reversed
end
