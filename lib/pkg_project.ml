open Ocpkg_format
open Sys_util
open Result_syntax

include Pkg_build_types.Project

module Catalog = struct
  type t = { root : string; digest : Sha256.t; recipes : recipe list }
end

let manifest_path root = Filename.concat root "ocpkg.mod"
let lock_path root = Filename.concat root "ocpkg.lock"
let vendor_dir (workspace : t) = Filename.concat workspace.root "vendor"

let existing_file path =
  match Unix.lstat path with
  | {Unix.st_kind = Unix.S_REG; _} -> true
  | _ -> false
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false

let decode path parser =
  let contents = read_file path in
  Result.map_error (fun msg -> path ^ ": " ^ msg) (parser contents)

let open_workspace () =
  let rec find directory =
    let path = manifest_path directory in
    if existing_file path then
      let+ manifest = decode path parse_manifest in
      {root = directory; manifest}
    else
      let parent = Filename.dirname directory in
      if parent = directory then Error "cannot find ocpkg.mod"
      else find parent
  in
  io_result (fun () -> find (Sys.getcwd ()))

let root_catalog () =
  match Target.installed_toolchain () with
  | Some root ->
      let path = Filename.concat root "snapshots/default.snap" in
      if Sys.file_exists path then Some path else None
  | None -> Target.search_upwards "packages/snapshots/default.snap"

let catalog_root (workspace : t) =
  let snapshot = workspace.manifest.snapshot in
  if snapshot = "default" then
    match Target.installed_toolchain () with
    | Some path -> path
    | None -> Option.value (Target.search_upwards "packages") ~default:workspace.root
  else Filename.dirname (resolve_relative ~root:workspace.root snapshot)

let catalog (workspace : t) =
  io_result (fun () ->
    let snapshot = workspace.manifest.snapshot in
    let path =
      if snapshot = "default" then root_catalog ()
      else Some (resolve_relative ~root:workspace.root snapshot)
    in
    match path with
    | None -> Error "cannot find the default package snapshot"
    | Some path ->
        let contents = read_file path in
        let* recipes = Result.map_error (fun msg -> path ^ ": " ^ msg) (parse_snapshot contents) in
        let root = catalog_root workspace in
        Ok {Catalog.root; digest = Sha256.string contents; recipes})

let cache_dir () = Target.cache_dir ()

let archive_cache () =
  let+ dir = cache_dir () in
  Filename.concat dir "archives"

let relative_dir ~from_dir ~to_dir =
  let split path =
    String.split_on_char '/' path
    |> List.filter (fun part -> part <> "" && part <> ".")
  in
  let rec drop_common a b =
    match a, b with
    | x :: xs, y :: ys when x = y -> drop_common xs ys
    | _ -> a, b
  in
  let up, down = drop_common (split from_dir) (split to_dir) in
  match List.map (fun _ -> "..") up @ down with
  | [] -> "."
  | parts -> String.concat "/" parts

let resolve_path_entry ~parent_dir raw_dir =
  let candidate = resolve_relative ~root:parent_dir raw_dir in
  try
    let canonical = Unix.realpath candidate in
    match (Unix.lstat canonical).st_kind with
    | Unix.S_DIR -> Ok canonical
    | _ -> Error ("path dependency is not a directory: " ^ candidate)
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> Error ("missing path dependency directory: " ^ candidate)
  | Unix.Unix_error (code, op, path) -> Error (unix_error code op path)

module Pkg_map = Map.Make (Package_name)
module Pkg_set = Set.Make (Package_name)

let resolve_paths (workspace : t) =
  io_result (fun () ->
    let children dir paths = List.map (fun child -> dir, child) paths in
    let resolve state (parent_dir, (dep_name, raw_dir)) =
      let name_str = Package_name.to_string dep_name in
      match state with
      | Digraph.Visiting -> Error ("package dependency cycle: " ^ name_str)
      | previous ->
          let* dir = resolve_path_entry ~parent_dir raw_dir in
          match previous with
          | Digraph.Visited existing when existing.path_root = dir -> Ok None
          | Visited existing ->
              Error (Printf.sprintf "conflicting paths for %s: %s vs %s" name_str existing.path_root dir)
          | Visiting -> assert false
          | Pending ->
              let modfile = manifest_path dir in
              if not (existing_file modfile) then Error ("missing path package manifest: " ^ modfile)
              else
                let* m = decode modfile parse_manifest in
                if m.project <> dep_name then
                  Error (Printf.sprintf "path package %s claims module %s" name_str (Package_name.to_string m.project))
                else if m.kind <> Static && m.kind <> Ppx then
                  Error ("path package must have kind static or ppx: " ^ name_str)
                else if m.replacements <> [] then
                  Error ("path package cannot declare replace: " ^ name_str)
                else
                  let pkg = { path_pkg_name = dep_name; path_root = dir; path_manifest = m } in
                  Ok (Some (pkg, children dir m.paths))
    in
    Digraph.dependency_order ~active:[workspace.manifest.project] ~key:(fun (_, (name, _)) -> name)
      ~resolve (children workspace.root workspace.manifest.paths))

let merged_requirements (manifest : manifest) (path_packages : path_package list) =
  let path_names =
    List.fold_left (fun s p -> Pkg_set.add p.path_pkg_name s) Pkg_set.empty path_packages
  in
  let check_req tbl (req : requirement) =
    let key = Package_name.to_string req.name in
    if Pkg_set.mem req.name path_names then
      Error ("package declared as both path and require: " ^ key)
    else
      match Pkg_map.find_opt req.name tbl with
      | Some existing when existing <> req.version ->
          Error (Printf.sprintf "conflicting versions for %s: %s vs %s" key existing req.version)
      | Some _ -> Ok tbl
      | None -> Ok (Pkg_map.add req.name req.version tbl)
  in
  let all_reqs =
    manifest.requirements @ List.concat_map (fun p -> p.path_manifest.requirements) path_packages
  in
  let rec collect tbl = function
    | [] ->
        Ok (Pkg_map.fold (fun name version acc -> {name; version} :: acc) tbl [] |> List.rev)
    | req :: rest ->
        let* tbl = check_req tbl req in
        collect tbl rest
  in
  collect Pkg_map.empty all_reqs

let catalog_rewriters (manifest : manifest) path_packages =
  let paths =
    List.fold_left (fun acc pkg -> Pkg_map.add pkg.path_pkg_name pkg acc)
      Pkg_map.empty path_packages
  in
  let declarations =
    manifest.ppx @ List.concat_map (fun pkg -> pkg.path_manifest.ppx) path_packages
  in
  let+ names =
    List.fold_left (fun acc (rewriter : Rewriter.t) ->
      let* names = acc in
      match Pkg_map.find_opt rewriter.package paths with
      | None -> Ok (Pkg_set.add rewriter.package names)
      | Some pkg when pkg.path_manifest.kind = Ppx -> Ok names
      | Some _ -> Error ("not a PPX package: " ^ Package_name.to_string rewriter.package))
      (Ok Pkg_set.empty) declarations
  in
  Pkg_set.elements names

let make_path_locks ~root path_packages =
  io_result (fun () ->
    let canonical_root = Unix.realpath root in
    Ok (List.map (fun p ->
      { path_name = p.path_pkg_name; directory = relative_dir ~from_dir:canonical_root ~to_dir:p.path_root })
      path_packages
    |> List.sort (fun a b -> Package_name.compare a.path_name b.path_name)))

let make_lock (workspace : t) (catalog : Catalog.t) =
  let* path_packages = resolve_paths workspace in
  let* requirements = merged_requirements workspace.manifest path_packages in
  let* ppx = catalog_rewriters workspace.manifest path_packages in
  let* closure = Pkg_vendor.resolve ~ppx ~catalog:catalog.recipes requirements in
  let path_names =
    List.fold_left (fun s p -> Pkg_set.add p.path_pkg_name s) Pkg_set.empty path_packages
  in
  match List.find_opt (fun r -> Pkg_set.mem r.package.name path_names) closure with
  | Some collision ->
      Error ("transitive catalog dependency collides with path package: " ^
             Package_name.to_string collision.package.name)
  | None ->
      let* packages = Pkg_vendor.pin ~project_root:workspace.root ~catalog_root:catalog.root
          ~replacements:workspace.manifest.replacements closure in
      let+ path_locks = make_path_locks ~root:workspace.root path_packages in
      {catalog = workspace.manifest.snapshot; digest = catalog.digest; packages; path_packages = path_locks}

let saved_lock (workspace : t) =
  let path = lock_path workspace.root in
  io_result (fun () ->
    match Unix.lstat path with
    | _ -> let+ lock = decode path parse_lock in Some lock
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Ok None)

let validate_lock (workspace : t) (saved : lock) =
  let manifest = workspace.manifest in
  if saved.catalog <> manifest.snapshot then Error "lock snapshot selection does not match the manifest"
  else
    let* path_packages = resolve_paths workspace in
    let* requirements = merged_requirements manifest path_packages in
    let* ppx = catalog_rewriters manifest path_packages in
    let* packages = Pkg_vendor.resolve ~ppx ~catalog:saved.packages requirements in
    let* expected_paths = make_path_locks ~root:workspace.root path_packages in
    let saved_paths =
      List.sort (fun a b -> Package_name.compare a.path_name b.path_name) saved.path_packages
    in
    let replacement (recipe : recipe) =
      match recipe.source with
      | Replacement path -> Some (recipe.package.name, path)
      | Archive _ | Local _ -> None
    in
    let sorted = List.sort compare in
    if List.length packages <> List.length saved.packages ||
       sorted (List.filter_map replacement packages) <> sorted manifest.replacements ||
       saved_paths <> expected_paths
    then Error "locked packages, paths, or replacements do not match the manifest"
    else Ok {saved with packages}

let read_lock ?missing (workspace : t) =
  let* saved = saved_lock workspace in
  match saved, missing with
  | Some saved, _ -> validate_lock workspace saved
  | None, Some lock -> Ok lock
  | None, None -> Error ("cannot find " ^ lock_path workspace.root)

let write_lock (workspace : t) lock =
  io_result (fun () ->
    write_if_changed (lock_path workspace.root) (print_lock lock);
    Ok ())

let write_manifest (workspace : t) =
  io_result (fun () ->
    write_if_changed (manifest_path workspace.root) (print_manifest workspace.manifest);
    Ok ())

let initialize ~name =
  io_result (fun () ->
    let root = Sys.getcwd () in
    if Sys.file_exists (manifest_path root) then Error "ocpkg.mod already exists"
    else
      let* name = match name with
        | Some name -> Package_name.of_string name
        | None -> match Package_name.of_string (Filename.basename root) with
          | Ok _ as found -> found
          | Error _ -> Package_name.of_string "app"
      in
      let* entry = Rel_path.of_string "src/main.ml" in
      let* source = Rel_path.of_string "src" in
      let manifest = { (project name) with entry = Some (Rel_path.to_string entry); source_dirs = [source] } in
      let workspace = {root; manifest} in
      let lock = {catalog = manifest.snapshot; digest = Sha256.string ""; packages = []; path_packages = []} in
      let entry = Rel_path.resolve ~root entry in
      mkdir_p (Filename.dirname entry);
      if not (Sys.file_exists entry) then write_if_changed entry "let () = print_endline \"Hello from OCaml!\"\n";
      let* () = write_manifest workspace in
      let+ () = write_lock workspace lock in
      workspace)

let write_dependencies ?(update_manifest = true) (workspace : t) lock =
  io_result (fun () ->
    let m_path = manifest_path workspace.root in
    let orig_manifest =
      if update_manifest && existing_file m_path then Some (read_file m_path) else None
    in
    let* () = if update_manifest then write_manifest workspace else Ok () in
    match write_lock workspace lock with
    | Ok () -> Ok ()
    | Error _ as error ->
        if update_manifest then
          (match orig_manifest with
           | Some contents -> write_if_changed m_path contents
           | None -> if existing_file m_path then Sys.remove m_path);
        error)

let with_lock mode (workspace : t) f =
  io_result (fun () ->
    let directory = Filename.concat workspace.root ".ocpkg" in
    mkdir_p directory;
    with_file_lock ~mode (Filename.concat directory "dependencies.lock") (fun () ->
      let* manifest = decode (manifest_path workspace.root) parse_manifest in
      f {workspace with manifest}))

let with_dependencies workspace f = with_lock Unix.F_RLOCK workspace f
let with_dependency_update workspace f = with_lock Unix.F_LOCK workspace f

let catalog_package (catalog : Catalog.t) key =
  match List.find_opt (fun recipe -> recipe.package.name = key) catalog.recipes with
  | Some recipe -> Ok recipe
  | None -> Error ("missing package: " ^ Package_name.to_string key)

let report_pack_changes ~previous (next : recipe list) =
  let find_pack name list =
    List.find_opt (fun r -> r.package.name = name) list
    |> Option.map (fun r -> r.contract_pack)
  in
  List.iter (fun r ->
    let pkg = Package_name.to_string r.package.name in
    let prev_pack = Option.join (find_pack r.package.name previous) in
    match prev_pack, r.contract_pack with
    | None, Some p ->
        Printf.printf "Contract pack %s: pinned %s (%s)\n%!"
          pkg p.revision (Rel_path.to_string p.path)
    | Some p, None ->
        Printf.printf "Contract pack %s: removed %s\n%!" pkg p.revision
    | Some a, Some b when a <> b ->
        Printf.printf "Contract pack %s: updated %s -> %s\n%!" pkg a.revision b.revision
    | _ -> ()) next

let update ?update_manifest ~mode (workspace : t) ~previous next =
  let+ () = Pkg_vendor.reconcile ~mode ~cache:archive_cache
    ~directory:(vendor_dir workspace) ~project_root:workspace.root
    ~catalog_root:(catalog_root workspace) ~previous
    ~next:next.packages (fun () -> write_dependencies ?update_manifest workspace next)
  in
  if previous <> [] || List.exists (fun r -> r.contract_pack <> None) next.packages then
    report_pack_changes ~previous next.packages

let replace_requirements (manifest : manifest) (selected : requirement list) =
  let names = List.map (fun (item : requirement) -> item.name) selected in
  {manifest with requirements = selected @ List.filter (fun (item : requirement) ->
    not (List.mem item.name names)) manifest.requirements}

let pin_selection workspace previous (catalog : Catalog.t) selected =
  let* latest = Pkg_vendor.resolve ~catalog:catalog.recipes selected in
  let names = List.map (fun recipe -> recipe.package.name) latest in
  let retained = List.filter (fun recipe -> not (List.mem recipe.package.name names)) previous.packages in
  let known = List.map (fun recipe -> recipe.package.name) (latest @ retained) in
  let recipes = latest @ retained @ List.filter (fun recipe ->
    not (List.mem recipe.package.name known)) catalog.recipes in
  make_lock workspace {catalog with recipes}

let add ~fetch workspace specs =
  with_dependency_update workspace @@ fun workspace ->
  let missing = {catalog = workspace.manifest.snapshot; digest = Sha256.string ""; packages = []; path_packages = []} in
  let* previous = read_lock ~missing workspace in
  let* catalog = catalog workspace in
  let specs =
    match specs with
    | [name; version] when not (String.contains name '@') &&
                           List.exists (fun recipe -> Package_name.to_string recipe.package.name = name &&
                             recipe.package.version = version) catalog.recipes &&
                           not (List.exists (fun recipe -> Package_name.to_string recipe.package.name = version) catalog.recipes) ->
        [name ^ "@" ^ version]
    | specs -> specs
  in
  let request spec =
    let raw_name, version = match String.index_opt spec '@' with
      | Some i -> String.sub spec 0 i, Some (String.sub spec (i + 1) (String.length spec - i - 1))
      | None -> spec, None in
    let* name = Package_name.of_string raw_name in
    let* recipe = catalog_package catalog name in
    Ok {recipe.package with version = Option.value ~default:recipe.package.version version}
  in
  let* selected = Result_list.map request (List.sort_uniq String.compare specs) in
  let selected = List.sort_uniq compare selected in
  let names = List.map (fun (item : requirement) -> item.name) selected in
  if List.length names <> List.length (List.sort_uniq Package_name.compare names) then
    Error "a package was requested with multiple versions"
  else
    let workspace = {workspace with manifest = replace_requirements workspace.manifest selected} in
    let* lock = pin_selection workspace previous catalog selected in
    let+ () = update ~mode:(Materialize fetch) workspace ~previous:previous.packages lock in
    selected

let direct_names (manifest : manifest) specs =
  let* names = Result_list.map Package_name.of_string specs in
  match List.find_opt (fun name ->
    not (List.exists (fun (item : requirement) -> item.name = name) manifest.requirements)) names with
  | Some name -> Error ("not a direct dependency: " ^ Package_name.to_string name)
  | None -> Ok (List.sort_uniq Package_name.compare names)

let remove workspace specs =
  with_dependency_update workspace @@ fun workspace ->
  let manifest = workspace.manifest in
  let* previous = read_lock workspace in
  let* names = direct_names manifest specs in
  let requirements = List.filter (fun (item : requirement) -> not (List.mem item.name names))
    manifest.requirements in
  let* path_packages = resolve_paths workspace in
  let merged_manifest = { manifest with requirements } in
  let* effective = merged_requirements merged_manifest path_packages in
  let* packages = Pkg_vendor.resolve ~catalog:previous.packages effective in
  let replacements = List.filter (fun (name, _) ->
    List.exists (fun recipe -> name = recipe.package.name) packages) manifest.replacements in
  let workspace = {workspace with manifest = {manifest with requirements; replacements}} in
  let* path_locks = make_path_locks ~root:workspace.root path_packages in
  update ~mode:Refresh workspace ~previous:previous.packages {previous with packages; path_packages = path_locks}

let upgrade ~fetch workspace specs =
  with_dependency_update workspace @@ fun workspace ->
  let manifest = workspace.manifest in
  let* previous = read_lock workspace in
  let* catalog = catalog workspace in
  let* names = if specs = [] then Ok (List.map (fun (item : requirement) -> item.name) manifest.requirements)
    else direct_names manifest specs in
  let* selected = Result_list.map (fun name -> let+ recipe = catalog_package catalog name in recipe.package) names in
  let workspace = {workspace with manifest = replace_requirements manifest selected} in
  let* lock = pin_selection workspace previous catalog selected in
  update ~mode:(Materialize fetch) workspace ~previous:previous.packages lock

let tidy workspace =
  with_dependency_update workspace @@ fun workspace ->
  let* previous = saved_lock workspace in
  let* catalog = catalog workspace in
  let* lock = make_lock workspace catalog in
  let previous = Option.fold ~none:[] ~some:(fun lock -> lock.packages) previous in
  update ~update_manifest:false ~mode:Refresh workspace ~previous lock

let vendor ~fetch ~offline workspace =
  with_dependency_update workspace @@ fun workspace ->
  let* lock = read_lock workspace in
  let* cache = archive_cache () in
  let+ () = Pkg_vendor.vendor ~fetch ~offline ~cache ~vendor:(vendor_dir workspace)
      ~project_root:workspace.root ~catalog_root:(catalog_root workspace) lock.packages in
  List.length lock.packages
