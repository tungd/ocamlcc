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
let with_entry_lock store key f =
  let key = Sha256.to_hex key in
  with_file_lock (Filename.concat store (key ^ ".lock"))
    (fun () -> f (Filename.concat store key))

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
          if verify hasher target then Some {directory = data target; hit = true}
          else None)
  with Sys_error _ | Unix.Unix_error _ -> None

let ensure ?(hasher = default_hasher) ~store ~key build =
  io_result (fun () ->
    mkdir_p store;
    with_entry_lock store key (fun target ->
      if verify hasher target then Ok {directory = data target; hit = true}
      else
        let staging = Filename.temp_dir ~temp_dir:store
            (Printf.sprintf ".stage-%d-" (Unix.getpid ())) "" in
        let renamed = ref false in
        Fun.protect ~finally:(fun () -> if not !renamed then rm_rf staging) (fun () ->
          let temporary = data staging in
          Sys.mkdir temporary 0o700;
          let* () = build temporary in
          let+ digest = Sha256.tree_hash temporary in
          write_file (seal staging) (Sha256.to_hex digest ^ "\n");
          rm_rf target;
          Sys.rename staging target;
          renamed := true;
          {directory = data target; hit = false})))

let ensure_file ?hasher ~store ~key filename build =
  let+ entry = ensure ?hasher ~store ~key (fun dir -> build (Filename.concat dir filename)) in
  Filename.concat entry.directory filename
