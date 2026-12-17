open Sys_util
open Result_syntax

type disk_stat = {
  device : int64;
  inode : int64;
  nlink : int;
  size : int64;
  allocated : int64;
  kind : int;
}

external lstat_disk : string -> (disk_stat, string) result = "ocpkg_lstat_disk"

type options = {
  dry_run : bool;
  max_age_days : float option;
  max_size_mb : int64 option;
  include_workspace : bool;
  json : bool;
}

type report = {
  dry_run : bool;
  shared_cache : string;
  workspace : string option;
  estimated_reclaimable_bytes : int64;
  actual_reclaimed_bytes : int64;
  removed_entries : int;
  skipped_leased : int;
  corrupt_or_temp_removed : int;
  remaining_bytes : int64;
}

let shared_build_stores =
  ["pkg"; "path-unit"; "unit"; "ppx"; "ppx-entry"; "ppx-ast";
   "stdlib"; "runtime"; "occ-unit"; "occ-obj"; "occ-c"]

let workspace_build_stores =
  [".ocpkg/cache/unit"; ".ocpkg/cache/link"; ".ocpkg/cache/merlin"]

let is_hex_key s =
  String.length s = 64 &&
  String.for_all (function '0'..'9' | 'a'..'f' -> true | _ -> false) s

let parse_stage_pid name =
  if not (String.starts_with ~prefix:".stage-" name) then None
  else
    let rest = String.sub name 7 (String.length name - 7) in
    match String.index_opt rest '-' with
    | Some idx -> int_of_string_opt (String.sub rest 0 idx)
    | None -> int_of_string_opt rest

let pid_alive pid =
  if pid <= 0 then false
  else
    try Unix.kill pid 0; true
    with
    | Unix.Unix_error (Unix.ESRCH, _, _) -> false
    | Unix.Unix_error (Unix.EPERM, _, _) -> true

let path_allocated_bytes root =
  let rec visit acc path =
    match lstat_disk path with
    | Error _ -> acc
    | Ok st ->
        if st.kind = 0 then Int64.add acc st.allocated
        else if st.kind = 1 then
          match Sys.readdir path with
          | names -> Array.fold_left (fun a n -> visit a (Filename.concat path n)) acc names
          | exception Sys_error _ -> acc
        else acc
  in
  visit 0L root

let is_dir path =
  match Unix.lstat path with
  | { Unix.st_kind = Unix.S_DIR; _ } -> true
  | _ -> false
  | exception Unix.Unix_error _ -> false

let is_reg path =
  match Unix.lstat path with
  | { Unix.st_kind = Unix.S_REG; _ } -> true
  | _ -> false
  | exception Unix.Unix_error _ -> false

type candidate =
  | Build_entry of { store : string; key_hex : string; path : string; mtime : float; alloc : int64 }
  | Proof_file of { path : string; mtime : float; alloc : int64 }

let candidate_mtime = function
  | Build_entry c -> c.mtime
  | Proof_file c -> c.mtime

let candidate_alloc = function
  | Build_entry c -> c.alloc
  | Proof_file c -> c.alloc

let candidate_path = function
  | Build_entry c -> c.path
  | Proof_file c -> c.path

let scan_stores ?workspace ~shared_cache ~now ~dry_run () =
  let estimated = ref 0L in
  let actual = ref 0L in
  let removed = ref 0 in
  let skipped_leased = ref 0 in
  let corrupt_or_temp = ref 0 in
  let valid = ref [] in

  let build_stores =
    List.map (Filename.concat shared_cache) shared_build_stores
    @ match workspace with
      | None -> []
      | Some root -> List.map (Filename.concat root) workspace_build_stores
  in
  List.iter (fun store ->
    if is_dir store then
      let names = try Sys.readdir store with Sys_error _ -> [||] in
      Array.iter (fun name ->
        if name = ".leases" || Filename.check_suffix name ".lock" then ()
        else
          let path = Filename.concat store name in
          if String.starts_with ~prefix:".stage-" name then begin
            let mtime = match Unix.lstat path with st -> st.Unix.st_mtime | exception Unix.Unix_error _ -> now in
            let stale = match parse_stage_pid name with
              | Some pid -> not (pid_alive pid) || now -. mtime > 3600.0
              | None -> true
            in
            if stale then begin
              let alloc = path_allocated_bytes path in
              estimated := Int64.add !estimated alloc;
              incr corrupt_or_temp;
              incr removed;
              if not dry_run then begin
                rm_rf path;
                actual := Int64.add !actual alloc
              end
            end
          end else if is_dir path then begin
            let digest = Filename.concat path "digest" in
            let data = Filename.concat path "data" in
            if is_hex_key name && is_reg digest && is_dir data then begin
              let alloc = path_allocated_bytes path in
              let mtime = Build_cache.last_used path in
              valid := Build_entry { store; key_hex = name; path; mtime; alloc } :: !valid
            end else begin
              let alloc = path_allocated_bytes path in
              if dry_run then begin
                if Build_cache.is_leased ~store ~key_hex:name then incr skipped_leased
                else begin
                  estimated := Int64.add !estimated alloc;
                  incr corrupt_or_temp;
                  incr removed
                end
              end else
                match Build_cache.try_evict ~store ~key_hex:name with
                | `Removed ->
                    estimated := Int64.add !estimated alloc;
                    actual := Int64.add !actual alloc;
                    incr corrupt_or_temp;
                    incr removed
                | `Leased -> incr skipped_leased
                | `Missing -> ()
            end
          end else if Filename.check_suffix name ".tmp" && is_reg path then begin
            let alloc = path_allocated_bytes path in
            estimated := Int64.add !estimated alloc;
            incr corrupt_or_temp;
            incr removed;
            if not dry_run then begin
              (try Sys.remove path with Sys_error _ -> ());
              actual := Int64.add !actual alloc
            end
          end) names) build_stores;

  let proof_dirs =
    [Filename.concat shared_cache "proof"; Filename.concat shared_cache "summary"]
    @ match workspace with
      | None -> []
      | Some root ->
          [Filename.concat root ".ocpkg/cache/proof";
           Filename.concat root ".ocpkg/cache/summary"]
  in
  List.iter (fun dir ->
    if is_dir dir then
      let names = try Sys.readdir dir with Sys_error _ -> [||] in
      Array.iter (fun name ->
        if Filename.check_suffix name ".proved" || Filename.check_suffix name ".sum" then
          let path = Filename.concat dir name in
          match lstat_disk path with
          | Ok st when st.kind = 0 ->
              let mtime = match Unix.lstat path with u -> u.Unix.st_mtime | exception Unix.Unix_error _ -> now in
              valid := Proof_file { path; mtime; alloc = st.allocated } :: !valid
          | _ -> ()
        else if Filename.check_suffix name ".tmp" then
          let path = Filename.concat dir name in
          if is_reg path then begin
            let alloc = path_allocated_bytes path in
            estimated := Int64.add !estimated alloc;
            incr corrupt_or_temp;
            incr removed;
            if not dry_run then begin
              (try Sys.remove path with Sys_error _ -> ());
              actual := Int64.add !actual alloc
            end
          end) names) proof_dirs;

  (!estimated, !actual, !removed, !skipped_leased, !corrupt_or_temp, !valid, build_stores, proof_dirs)

let prune ?(now = Unix.gettimeofday ()) ?workspace ~shared_cache (options : options) =
  let est, act, removed, skipped, corrupt, valid, build_stores, proof_dirs =
    scan_stores ?workspace ~shared_cache ~now ~dry_run:options.dry_run ()
  in
  let estimated = ref est in
  let actual = ref act in
  let removed = ref removed in
  let skipped_leased = ref skipped in

  let age_evict, survivors =
    match options.max_age_days with
    | None -> [], valid
    | Some days ->
        let cutoff = days *. 86400.0 in
        List.partition (fun item -> now -. candidate_mtime item >= cutoff) valid
  in
  let size_evict =
    match options.max_size_mb with
    | None -> []
    | Some limit_mb ->
        let limit_bytes = Int64.mul limit_mb 1048576L in
        let total = List.fold_left (fun acc item -> Int64.add acc (candidate_alloc item)) 0L survivors in
        if total <= limit_bytes then []
        else
          let ordered =
            List.sort (fun a b ->
              match Float.compare (candidate_mtime a) (candidate_mtime b) with
              | 0 -> String.compare (candidate_path a) (candidate_path b)
              | c -> c) survivors
          in
          let rec pick remaining acc = function
            | [] -> List.rev acc
            | _ when remaining <= limit_bytes -> List.rev acc
            | item :: rest ->
                pick (Int64.sub remaining (candidate_alloc item)) (item :: acc) rest
          in
          pick total [] ordered
  in
  let to_evict = age_evict @ size_evict in
  List.iter (function
    | Build_entry c ->
        if options.dry_run then begin
          if Build_cache.is_leased ~store:c.store ~key_hex:c.key_hex then incr skipped_leased
          else begin
            estimated := Int64.add !estimated c.alloc;
            incr removed
          end
        end else
          (match Build_cache.try_evict ~store:c.store ~key_hex:c.key_hex with
           | `Removed ->
               estimated := Int64.add !estimated c.alloc;
               actual := Int64.add !actual c.alloc;
               incr removed
           | `Leased -> incr skipped_leased
           | `Missing -> ())
    | Proof_file c ->
        if options.dry_run then begin
          estimated := Int64.add !estimated c.alloc;
          incr removed
        end else if is_reg c.path then begin
          (try Sys.remove c.path with Sys_error _ -> ());
          estimated := Int64.add !estimated c.alloc;
          actual := Int64.add !actual c.alloc;
          incr removed
        end) to_evict;

  let remaining_bytes =
    let build_rem = List.fold_left (fun acc store -> Int64.add acc (path_allocated_bytes store)) 0L build_stores in
    List.fold_left (fun acc dir -> Int64.add acc (path_allocated_bytes dir)) build_rem proof_dirs
  in
  Ok {
    dry_run = options.dry_run;
    shared_cache;
    workspace;
    estimated_reclaimable_bytes = !estimated;
    actual_reclaimed_bytes = if options.dry_run then 0L else !actual;
    removed_entries = !removed;
    skipped_leased = !skipped_leased;
    corrupt_or_temp_removed = corrupt;
    remaining_bytes;
  }

let format_text r =
  Printf.sprintf
    "Prune (%s): removed %d entries (%d corrupt/temp, %d leased skipped)\nEstimated reclaimable: %Ld B\nActual reclaimed: %Ld B\nRemaining cache bytes: %Ld B\nPreserved: sources, vendor/, archives/, stat-index/, .ocpkg/bin/\n"
    (if r.dry_run then "dry-run" else "applied")
    r.removed_entries r.corrupt_or_temp_removed r.skipped_leased
    r.estimated_reclaimable_bytes r.actual_reclaimed_bytes r.remaining_bytes

let format_json r =
  let ws = match r.workspace with None -> "null" | Some s -> Tool_json.string s in
  let bool_json b = if b then "true" else "false" in
  Tool_json.object_ [
    "dry_run", bool_json r.dry_run;
    "workspace", ws;
    "shared_cache", Tool_json.string r.shared_cache;
    "estimated_reclaimable_bytes", Int64.to_string r.estimated_reclaimable_bytes;
    "actual_reclaimed_bytes", Int64.to_string r.actual_reclaimed_bytes;
    "removed_entries", Tool_json.int r.removed_entries;
    "skipped_leased", Tool_json.int r.skipped_leased;
    "corrupt_or_temp_removed", Tool_json.int r.corrupt_or_temp_removed;
    "remaining_bytes", Int64.to_string r.remaining_bytes;
  ]

let parse_options args =
  let rec parse (acc : options) = function
    | [] -> Ok acc
    | "--dry-run" :: rest -> parse { acc with dry_run = true } rest
    | "--include-workspace" :: rest -> parse { acc with include_workspace = true } rest
    | "--json" :: rest -> parse { acc with json = true } rest
    | "--max-age-days" :: raw :: rest -> (
        match float_of_string_opt raw with
        | Some d when d >= 0.0 -> parse { acc with max_age_days = Some d } rest
        | _ -> Error ("invalid --max-age-days: " ^ raw))
    | "--max-age-days" :: [] -> Error "missing value for --max-age-days"
    | "--max-size-mb" :: raw :: rest -> (
        match Int64.of_string_opt raw with
        | Some m when m >= 0L -> parse { acc with max_size_mb = Some m } rest
        | _ -> Error ("invalid --max-size-mb: " ^ raw))
    | "--max-size-mb" :: [] -> Error "missing value for --max-size-mb"
    | flag :: _ -> Error ("unknown prune option: " ^ flag)
  in
  parse { dry_run = false; max_age_days = None; max_size_mb = None; include_workspace = false; json = false } args

let run ?workspace args =
  let* opts = parse_options args in
  let ws =
    if not opts.include_workspace then None
    else match workspace with
      | Some (w : Pkg_project.t) -> Some w.root
      | None -> Result.to_option (Pkg_project.open_workspace ()) |> Option.map (fun (w : Pkg_project.t) -> w.root)
  in
  let* shared_cache = Pkg_project.cache_dir () in
  let+ report = prune ?workspace:ws ~shared_cache opts in
  if opts.json then format_json report else format_text report
