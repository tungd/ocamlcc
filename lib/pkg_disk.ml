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

type scope = Workspace | Shared_cache

type category_metrics = {
  id : string;
  label : string;
  scope : scope;
  files : int;
  unique_inodes : int;
  logical_bytes : int64;
  allocated_bytes : int64;
  duplicate_content_bytes : int64;
}

type totals = {
  files : int;
  unique_inodes : int;
  logical_bytes : int64;
  allocated_bytes : int64;
  duplicate_content_bytes : int64;
}

type report = {
  workspace : string option;
  shared_cache : string;
  categories : category_metrics list;
  workspace_totals : totals;
  shared_cache_totals : totals;
  overall : totals;
  shared_extents : string;
}

module Inode_key = struct
  type t = int64 * int64
  let compare (d1, i1) (d2, i2) =
    match Int64.compare d1 d2 with
    | 0 -> Int64.compare i1 i2
    | c -> c
end

module Inode_map = Map.Make (Inode_key)

type unique_file = {
  path : string;
  size : int64;
  allocated : int64;
}

type bucket = {
  id : string;
  label : string;
  scope : scope;
  mutable files : int;
  mutable inodes : unique_file Inode_map.t;
}

let make_bucket id label scope = { id; label; scope; files = 0; inodes = Inode_map.empty }

let category_specs = [
  "vendor", "Vendor sources", Workspace;
  "executables", "Workspace executables", Workspace;
  "debug_info", "Debug information", Workspace;
  "solver", "Solver proofs", Workspace;
  "workspace_cache", "Workspace cache", Workspace;
  "temporary", "Temporary build files", Workspace;
  "shared_archives", "Shared download archives", Shared_cache;
  "shared_packages", "Shared compiled packages", Shared_cache;
  "shared_units", "Shared compiled root units", Shared_cache;
  "shared_proofs", "Shared solver proofs", Shared_cache;
  "shared_summaries", "Shared verification summaries", Shared_cache;
  "shared_stdlib", "Shared stdlib builds", Shared_cache;
  "shared_runtime", "Shared runtime builds", Shared_cache;
  "shared_ppx", "Shared PPX artifacts", Shared_cache;
  "shared_occ", "Shared compiler cache", Shared_cache;
  "shared_index", "Shared stat index", Shared_cache;
  "shared_other", "Shared other cache", Shared_cache;
]

let is_temp_component name = String.starts_with ~prefix:".stage-" name

let is_temp_file name = Filename.check_suffix name ".tmp"

let is_debug_dir name = Filename.check_suffix name ".dSYM"

let is_debug_file name =
  Filename.check_suffix name ".dwo" || Filename.check_suffix name ".pdb"

let classify_workspace ~in_vendor parts =
  let has_temp =
    match parts with
    | [] -> false
    | _ ->
        let last = List.nth parts (List.length parts - 1) in
        List.exists is_temp_component parts || is_temp_file last
  in
  let has_debug =
    match parts with
    | [] -> false
    | _ ->
        let last = List.nth parts (List.length parts - 1) in
        List.exists is_debug_dir parts || is_debug_file last
  in
  if not in_vendor && has_temp then "temporary"
  else if has_debug then "debug_info"
  else if in_vendor then "vendor"
  else
    match parts with
    | "bin" :: _ -> "executables"
    | "cache" :: "proof" :: _ -> "solver"
    | _ -> "workspace_cache"

let classify_shared parts =
  let has_temp =
    match parts with
    | [] -> false
    | _ ->
        let last = List.nth parts (List.length parts - 1) in
        List.exists is_temp_component parts || is_temp_file last
  in
  let has_debug =
    match parts with
    | [] -> false
    | _ ->
        let last = List.nth parts (List.length parts - 1) in
        List.exists is_debug_dir parts || is_debug_file last
  in
  if has_temp then "temporary"
  else if has_debug then "debug_info"
  else
    match parts with
    | "archives" :: _ -> "shared_archives"
    | ("pkg" | "path-unit") :: _ -> "shared_packages"
    | "unit" :: _ -> "shared_units"
    | "proof" :: _ -> "shared_proofs"
    | "summary" :: _ -> "shared_summaries"
    | "stdlib" :: _ -> "shared_stdlib"
    | "runtime" :: _ -> "shared_runtime"
    | ("ppx" | "ppx-entry" | "ppx-ast") :: _ -> "shared_ppx"
    | ("occ-unit" | "occ-obj" | "occ-c") :: _ -> "shared_occ"
    | "stat-index" :: _ -> "shared_index"
    | _ -> "shared_other"

let compute_duplicates ~hash_memo inodes =
  let by_size = Hashtbl.create 64 in
  Inode_map.iter (fun key info ->
    if info.size > 0L then begin
      let prev = Option.value ~default:[] (Hashtbl.find_opt by_size info.size) in
      Hashtbl.replace by_size info.size ((key, info.path) :: prev)
    end) inodes;
  let hash_of (key, path) =
    match Hashtbl.find_opt hash_memo key with
    | Some res -> res
    | None ->
        let res = Result.map Sha256.to_hex (Sha256.file path) in
        Hashtbl.replace hash_memo key res;
        res
  in
  let duplicate_bytes = ref 0L in
  Hashtbl.iter (fun size entries ->
    match entries with
    | [] | [_] -> ()
    | _ ->
        let by_hash = Hashtbl.create (List.length entries) in
        List.iter (fun entry ->
          match hash_of entry with
          | Ok hex ->
              let count = Option.value ~default:0 (Hashtbl.find_opt by_hash hex) in
              Hashtbl.replace by_hash hex (count + 1)
          | Error _ -> ()) entries;
        Hashtbl.iter (fun _hex count ->
          if count > 1 then
            let extra = Int64.mul (Int64.of_int (count - 1)) size in
            duplicate_bytes := Int64.add !duplicate_bytes extra) by_hash) by_size;
  !duplicate_bytes

let totals_of ~hash_memo files inodes =
  let logical_bytes = ref 0L in
  let allocated_bytes = ref 0L in
  let unique_inodes = Inode_map.cardinal inodes in
  Inode_map.iter (fun _ info ->
    logical_bytes := Int64.add !logical_bytes info.size;
    allocated_bytes := Int64.add !allocated_bytes info.allocated) inodes;
  let duplicate_content_bytes = compute_duplicates ~hash_memo inodes in
  { files; unique_inodes;
    logical_bytes = !logical_bytes;
    allocated_bytes = !allocated_bytes;
    duplicate_content_bytes }

let scan_tree ~classify root ~record =
  let rec visit rev_parts path =
    match lstat_disk path with
    | Error _ -> ()
    | Ok st ->
        if st.kind = 0 then
          record (classify (List.rev rev_parts)) path st
        else if st.kind = 1 then
          match Sys.readdir path with
          | names ->
              Array.iter (fun name ->
                visit (name :: rev_parts) (Filename.concat path name)) names
          | exception Sys_error _ -> ()
        else ()
  in
  visit [] root

let analyze ?workspace ~shared_cache () =
  let buckets =
    List.map (fun (id, label, scope) -> id, make_bucket id label scope) category_specs
  in
  let find_bucket id = List.assoc id buckets in
  let ws_files = ref 0 and ws_inodes = ref Inode_map.empty in
  let sc_files = ref 0 and sc_inodes = ref Inode_map.empty in
  let all_files = ref 0 and all_inodes = ref Inode_map.empty in
  let record scope_files scope_inodes cat path (st : disk_stat) =
    let key = (st.device, st.inode) in
    let info = { path; size = st.size; allocated = st.allocated } in
    let b = find_bucket cat in
    b.files <- b.files + 1;
    if not (Inode_map.mem key b.inodes) then
      b.inodes <- Inode_map.add key info b.inodes;
    incr scope_files;
    if not (Inode_map.mem key !scope_inodes) then
      scope_inodes := Inode_map.add key info !scope_inodes;
    incr all_files;
    if not (Inode_map.mem key !all_inodes) then
      all_inodes := Inode_map.add key info !all_inodes
  in
  (match workspace with
   | None -> ()
   | Some root ->
       scan_tree ~classify:(classify_workspace ~in_vendor:true)
         (Filename.concat root "vendor") ~record:(record ws_files ws_inodes);
       scan_tree ~classify:(classify_workspace ~in_vendor:false)
         (Filename.concat root ".ocpkg") ~record:(record ws_files ws_inodes));
  scan_tree ~classify:classify_shared shared_cache ~record:(record sc_files sc_inodes);
  let hash_memo = Hashtbl.create 128 in
  let categories =
    List.filter_map (fun (_id, b) ->
      if workspace = None && b.scope = Workspace && b.files = 0 then None
      else
        let t = totals_of ~hash_memo b.files b.inodes in
        Some {
          id = b.id; label = b.label; scope = b.scope;
          files = t.files; unique_inodes = t.unique_inodes;
          logical_bytes = t.logical_bytes; allocated_bytes = t.allocated_bytes;
          duplicate_content_bytes = t.duplicate_content_bytes;
        }) buckets
  in
  Ok {
    workspace;
    shared_cache;
    categories;
    workspace_totals = totals_of ~hash_memo !ws_files !ws_inodes;
    shared_cache_totals = totals_of ~hash_memo !sc_files !sc_inodes;
    overall = totals_of ~hash_memo !all_files !all_inodes;
    shared_extents = "unknown";
  }

let format_bytes bytes =
  let b = Int64.to_float bytes in
  if bytes >= 1073741824L then Printf.sprintf "%.1f GiB" (b /. 1073741824.0)
  else if bytes >= 1048576L then Printf.sprintf "%.1f MiB" (b /. 1048576.0)
  else if bytes >= 1024L then Printf.sprintf "%.1f KiB" (b /. 1024.0)
  else Printf.sprintf "%Ld B" bytes

let scope_name = function Workspace -> "workspace" | Shared_cache -> "shared_cache"

let format_text report =
  let buf = Buffer.create 512 in
  Option.iter (fun root -> Printf.bprintf buf "Workspace: %s\n" root) report.workspace;
  Printf.bprintf buf "Shared cache: %s\n" report.shared_cache;
  Printf.bprintf buf "Shared extents: %s (filesystem extent sharing not queried)\n\n"
    report.shared_extents;
  Printf.bprintf buf "%-28s %8s %8s %12s %12s %12s\n"
    "Category" "Files" "Inodes" "Logical" "Allocated" "Duplicates";
  List.iter (fun (c : category_metrics) ->
    Printf.bprintf buf "%-28s %8d %8d %12s %12s %12s\n"
      c.label c.files c.unique_inodes
      (format_bytes c.logical_bytes)
      (format_bytes c.allocated_bytes)
      (format_bytes c.duplicate_content_bytes)) report.categories;
  Buffer.add_char buf '\n';
  let add_total name (t : totals) =
    Printf.bprintf buf "%-28s %8d %8d %12s %12s %12s\n"
      name t.files t.unique_inodes
      (format_bytes t.logical_bytes)
      (format_bytes t.allocated_bytes)
      (format_bytes t.duplicate_content_bytes)
  in
  if Option.is_some report.workspace then add_total "Workspace total" report.workspace_totals;
  add_total "Shared cache total" report.shared_cache_totals;
  add_total "Overall (deduped)" report.overall;
  Buffer.contents buf

let json_totals (t : totals) =
  Tool_json.object_ [
    "files", Tool_json.int t.files;
    "unique_inodes", Tool_json.int t.unique_inodes;
    "logical_bytes", Int64.to_string t.logical_bytes;
    "allocated_bytes", Int64.to_string t.allocated_bytes;
    "duplicate_content_bytes", Int64.to_string t.duplicate_content_bytes;
  ]

let json_category (c : category_metrics) =
  Tool_json.object_ [
    "id", Tool_json.string c.id;
    "label", Tool_json.string c.label;
    "scope", Tool_json.string (scope_name c.scope);
    "files", Tool_json.int c.files;
    "unique_inodes", Tool_json.int c.unique_inodes;
    "logical_bytes", Int64.to_string c.logical_bytes;
    "allocated_bytes", Int64.to_string c.allocated_bytes;
    "duplicate_content_bytes", Int64.to_string c.duplicate_content_bytes;
  ]

let format_json report =
  let ws = match report.workspace with None -> "null" | Some s -> Tool_json.string s in
  Tool_json.object_ [
    "workspace", ws;
    "shared_cache", Tool_json.string report.shared_cache;
    "shared_extents", "null";
    "shared_extents_note", Tool_json.string "filesystem extent sharing not queried";
    "categories", Tool_json.list json_category report.categories;
    "workspace_totals", json_totals report.workspace_totals;
    "shared_cache_totals", json_totals report.shared_cache_totals;
    "overall", json_totals report.overall;
  ]

let run ?workspace ~json () =
  let workspace = match workspace with
    | Some (w : Pkg_project.t) -> Some w.root
    | None -> Result.to_option (Pkg_project.open_workspace ()) |> Option.map (fun (w : Pkg_project.t) -> w.root)
  in
  let* shared_cache = Pkg_project.cache_dir () in
  let+ report = analyze ?workspace ~shared_cache () in
  if json then format_json report else format_text report
