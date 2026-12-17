open Sys_util
open Result_syntax

type hasher = {
  file : string -> (Sha256.t, string) result;
  tree : string -> (Sha256.t, string) result;
}

let default_hasher = { file = Sha256.file; tree = (fun path -> Sha256.tree_hash path) }

let key fields =
  let buffer = Buffer.create 512 in
  List.iter (fun (name, value) ->
    Printf.bprintf buffer "%d:%s%d:%s" (String.length name) name (String.length value) value)
    fields;
  Sha256.string (Buffer.contents buffer)

let digest_fields name digests =
  List.map Sha256.to_hex digests |> List.sort String.compare
  |> List.map (fun hex -> name, hex)

let fingerprints ?(hasher = default_hasher) paths =
  Result_list.map (fun path ->
    let+ digest = hasher.file path in path, Sha256.to_hex digest) paths

type entry = { directory : string; hit : bool }

let data directory = Filename.concat directory "data"
let seal directory = Filename.concat directory "digest"
let used_marker directory = Filename.concat directory "last-used"
let lease_dir store = Filename.concat store ".leases"

let touch_last_used directory =
  let marker = used_marker directory in
  try
    let fd = Unix.openfile marker [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_CLOEXEC] 0o600 in
    (try Unix.close fd with Unix.Unix_error _ -> ());
    let now = Unix.gettimeofday () in
    Unix.utimes marker now now
  with Unix.Unix_error _ -> ()

let with_entry_lock_hex store key_hex f =
  with_file_lock (Filename.concat store (key_hex ^ ".lock"))
    (fun () -> f (Filename.concat store key_hex))

let with_entry_lock store key f =
  with_entry_lock_hex store (Sha256.to_hex key) f

let verify hasher directory =
  let seal = seal directory in
  match Unix.lstat seal with
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false
  | {Unix.st_kind = Unix.S_REG; _} ->
      (match hasher.tree (data directory) with
       | Ok digest -> Sha256.to_hex digest = String.trim (read_file seal)
       | Error _ -> false)
  | _ -> false

let peek ?(hasher = default_hasher) ~store ~key () =
  try
    let target = Filename.concat store (Sha256.to_hex key) in
    match Unix.lstat (seal target) with
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> None
    | _ ->
        with_entry_lock store key (fun target ->
          if verify hasher target then begin
            touch_last_used target;
            Some {directory = data target; hit = true}
          end else None)
  with Sys_error _ | Unix.Unix_error _ -> None

let ensure ?(hasher = default_hasher) ~store ~key build =
  io_result (fun () ->
    mkdir_p store;
    with_entry_lock store key (fun target ->
      if verify hasher target then begin
        touch_last_used target;
        Ok {directory = data target; hit = true}
      end else
        let staging = Filename.temp_dir ~temp_dir:store
            (Printf.sprintf ".stage-%d-" (Unix.getpid ())) "" in
        let renamed = ref false in
        Fun.protect ~finally:(fun () -> if not !renamed then rm_rf staging) (fun () ->
          let temporary = data staging in
          Sys.mkdir temporary 0o700;
          let* () = build temporary in
          let+ digest = Sha256.tree_hash temporary in
          write_file (seal staging) (Sha256.to_hex digest ^ "\n");
          write_file (used_marker staging) "";
          rm_rf target;
          Sys.rename staging target;
          renamed := true;
          {directory = data target; hit = false})))

let ensure_file ?hasher ~store ~key filename build =
  let+ entry = ensure ?hasher ~store ~key (fun dir -> build (Filename.concat dir filename)) in
  Filename.concat entry.directory filename

type lease = {
  path : string;
  fd : Unix.file_descr;
  mutable released : bool;
}

let lease_seq = Atomic.make 0

let acquire_lease ~store ~key =
  let dir = lease_dir store in
  mkdir_p dir;
  let seq = Atomic.fetch_and_add lease_seq 1 in
  let path = Filename.concat dir (Printf.sprintf "%s.%d.%d.lease" (Sha256.to_hex key) (Unix.getpid ()) seq) in
  let fd = Unix.openfile path [Unix.O_RDWR; Unix.O_CREAT; Unix.O_CLOEXEC] 0o600 in
  (try Unix.lockf fd Unix.F_LOCK 0
   with exn ->
     (try Unix.close fd with Unix.Unix_error _ -> ());
     (try Unix.unlink path with Unix.Unix_error _ -> ());
     raise exn);
  { path; fd; released = false }

let release_lease lease =
  if not lease.released then begin
    lease.released <- true;
    (try Unix.unlink lease.path with Unix.Unix_error _ -> ());
    try Unix.close lease.fd with Unix.Unix_error _ -> ()
  end

let is_leased ~store ~key_hex =
  let dir = lease_dir store in
  if not (Sys.file_exists dir && Sys.is_directory dir) then false
  else
    let prefix = key_hex ^ "." in
    let rec check_entries i names =
      if i >= Array.length names then false
      else
        let name = names.(i) in
        if not (String.starts_with ~prefix name) then check_entries (i + 1) names
        else
          let path = Filename.concat dir name in
          let busy =
            match Unix.openfile path [Unix.O_RDWR; Unix.O_CLOEXEC] 0o600 with
            | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false
            | fd ->
                Fun.protect
                  ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
                  (fun () ->
                    match Unix.lockf fd Unix.F_TLOCK 0 with
                    | () ->
                        (try Unix.lockf fd Unix.F_ULOCK 0 with Unix.Unix_error _ -> ());
                        (try Unix.unlink path with Unix.Unix_error _ -> ());
                        false
                    | exception Unix.Unix_error ((Unix.EACCES | Unix.EAGAIN), _, _) -> true)
          in
          if busy then true else check_entries (i + 1) names
    in
    match Sys.readdir dir with
    | names -> check_entries 0 names
    | exception Sys_error _ -> false

let last_used entry_dir =
  let stat_mtime path =
    match Unix.lstat path with
    | st -> Some st.Unix.st_mtime
    | exception Unix.Unix_error _ -> None
  in
  match stat_mtime (used_marker entry_dir) with
  | Some t -> t
  | None -> (
      match stat_mtime (seal entry_dir) with
      | Some t -> t
      | None -> Option.value ~default:0.0 (stat_mtime entry_dir))

let try_evict ~store ~key_hex =
  if not (Sys.file_exists store && Sys.is_directory store) then `Missing
  else
    with_entry_lock_hex store key_hex (fun target ->
      if is_leased ~store ~key_hex then `Leased
      else if not (Sys.file_exists target) then `Missing
      else (rm_rf target; `Removed))
