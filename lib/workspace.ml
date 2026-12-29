open Ocpkg_format
open Sys_util
open Result_syntax

include Pkg_build_types.Workspace

let defaults = {
  product = Native {target = "host"; kind = None}; output = None; sysroot = None; depfile = None;
  test_name = None; extra_ldflags = []; verbose = false;
  verify_cache = false; contracts = false; verification = Warn; emit_header = None; jobs = Pkg_parallel.default_jobs ();
  progress = true; mode = Build_mode.Release; debug_info = None;
}

type dep_source =
  | Vendored of recipe
  | Path_pkg of Pkg_project.path_package

type pack = {
  source : dep_source;
  id : Sha256.t;
  directory : string;
  archive : string;
  extra_objects : string list;
  ldflags : string list;
  units : string list;
}

let empty_scope : Pkg_compile.scope =
  {visible = []; hidden = []; archives = []; package_keys = []}

let dep_name = function
  | Vendored recipe -> recipe.package.name
  | Path_pkg pkg -> pkg.path_pkg_name

let dep_name_str source = Package_name.to_string (dep_name source)

module Packages = Map.Make (Package_name)
module Package_names = Set.Make (Package_name)
module Reachable_packages = Digraph.Reachability (Package_names)

let is_rewriter = function
  | Vendored recipe -> recipe.is_ppx
  | Path_pkg pkg -> pkg.path_manifest.kind = Ppx

let manifest_dependencies sources (manifest : manifest) =
  let runtime_path (name, _) =
    match Packages.find_opt name sources with
    | Some source when is_rewriter source -> None
    | _ -> Some name
  in
  List.map (fun (req : requirement) -> req.name) manifest.requirements
  @ List.filter_map runtime_path manifest.paths

let dep_dependencies sources = function
  | Vendored recipe -> recipe.dependencies
  | Path_pkg pkg -> manifest_dependencies sources pkg.path_manifest

let dep_rewriters = function
  | Vendored recipe -> recipe.preprocess
  | Path_pkg pkg -> pkg.path_manifest.ppx

let dependency_closure ~sources ~dependencies roots =
  let resolve state name =
    let show = Package_name.to_string in
    match state with
    | Digraph.Visiting -> Error ("package dependency cycle: " ^ show name)
    | Visited _ -> Ok None
    | Pending ->
        match Packages.find_opt name sources with
        | None -> Error ("missing package: " ^ show name)
        | Some source -> Ok (Some (source, dependencies source))
  in
  Digraph.dependency_order ~key:Fun.id ~resolve roots

let dep_wrapping = function
  | Vendored recipe -> recipe.wrapping
  | Path_pkg pkg -> pkg.path_manifest.wrapping

let dep_exports = function
  | Vendored recipe -> recipe.exports
  | Path_pkg pkg -> pkg.path_manifest.exports

let dep_c_port = function
  | Vendored recipe -> recipe.c_port
  | Path_pkg pkg -> pkg.path_manifest.c_port

let dep_executable = function
  | Vendored recipe -> recipe.executable
  | Path_pkg _ -> None

let package_scope packs =
  List.fold_right (fun pack (scope : Pkg_compile.scope) ->
    let hidden =
      match dep_wrapping pack.source with
      | Flat -> scope.hidden
      | Wrapped _ -> Filename.concat pack.directory "private" :: scope.hidden
    in
    { visible = pack.directory :: scope.visible;
      hidden; archives = pack.archive :: scope.archives;
      package_keys = pack.id :: scope.package_keys }) packs empty_scope

let has_ocaml_suffix name =
  Filename.check_suffix name ".ml" || Filename.check_suffix name ".mli"

let module_sources = List.filter has_ocaml_suffix

let has_native_source_suffix name =
  Filename.check_suffix name ".c" || Filename.check_suffix name ".m"

let native_sources paths = List.filter has_native_source_suffix paths
let package_archive directory source = Filename.concat directory ("lib" ^ dep_name_str source ^ ".a")

let has_c_or_h_suffix name =
  has_native_source_suffix name || Filename.check_suffix name ".h"

let walk_sources ~accept ?(skip_dir = fun _ -> false) directory =
  let rec visit prefix acc dir =
    if skip_dir dir then acc
    else
      let names = Sys.readdir dir |> Array.to_list |> List.sort String.compare in
      List.fold_left (fun acc name ->
        if name = "" || name.[0] = '.' || name = "vendor" then acc
        else
          let path = Filename.concat dir name in
          let rel = if prefix = "" then name else prefix ^ "/" ^ name in
          match (Unix.lstat path).st_kind with
          | Unix.S_DIR -> visit rel acc path
          | Unix.S_REG when accept name -> (rel, path) :: acc
          | _ -> acc) acc names
  in
  List.rev (visit "" [] directory)

let is_excluded ~root excludes disk_path =
  let canonical_root = Unix.realpath root in
  let canonical_disk = Unix.realpath disk_path in
  List.exists (fun rel ->
    let excluded = Rel_path.resolve ~root:canonical_root rel in
    Sys.file_exists excluded && Unix.realpath excluded = canonical_disk) excludes

let collect_manifest_inputs ~root (manifest : manifest) =
  let pkg_label = Package_name.to_string manifest.project in
  let resolve ~label ~kind ~mismatch raw =
    let path = resolve_relative ~root raw in
    match (Unix.lstat path).st_kind with
    | actual when actual = kind -> Ok path
    | _ -> Error (Printf.sprintf "%s %s: %s" label mismatch path)
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
        Error (Printf.sprintf "missing %s: %s" label path)
  in
  let resolve_regular = resolve ~kind:Unix.S_REG ~mismatch:"requires a regular file" in
  let resolve_dir = resolve ~kind:Unix.S_DIR ~mismatch:"is not a directory" in
  let ocaml_tbl = Hashtbl.create 32 in
  let c_tbl = Hashtbl.create 32 in
  let add table label ~allow_override key disk_path =
    if Hashtbl.mem table key && not allow_override then
      Error (Printf.sprintf "duplicate %s in %s: %s" label pkg_label key)
    else begin
      Hashtbl.replace table key disk_path;
      Ok ()
    end
  in
  let add_ocaml ~allow_override path =
    add ocaml_tbl "OCaml source unit" ~allow_override (Filename.basename path) path
  in
  let add_c = add c_tbl "C source path" in
  let excluded path = is_excluded ~root manifest.excludes path in
  let* overlays = Result_list.map (resolve_dir ~label:"overlay directory") manifest.overlays in
  let overlay_realpaths = List.map Unix.realpath overlays in
  let skip_source_dir path = excluded path || List.mem (Unix.realpath path) overlay_realpaths in
  let files_under ~accept dir =
    walk_sources ~accept ~skip_dir:skip_source_dir dir
    |> List.filter (fun (_, p) -> not (excluded p))
  in
  let* source_dirs =
    Result_list.map (fun path -> resolve_dir ~label:"source directory" (Rel_path.to_string path)) manifest.source_dirs
  in
  let* () =
    Result_list.iter (fun dir ->
      files_under ~accept:has_ocaml_suffix dir
      |> Result_list.iter (fun (_, p) -> add_ocaml ~allow_override:false p))
      source_dirs
  in
  let* source_files = Result_list.map (resolve_regular ~label:"source_file") manifest.source_files in
  let* () = Result_list.iter (fun p -> add_ocaml ~allow_override:false p) source_files in
  let seen_header_dirs = Hashtbl.create 8 in
  let collect_sibling_headers rel_prefix dir =
    if not (Hashtbl.mem seen_header_dirs dir) then begin
      Hashtbl.add seen_header_dirs dir ();
      Sys.readdir dir |> Array.to_list |> List.sort String.compare
      |> List.filter (fun name -> Filename.check_suffix name ".h")
      |> Result_list.iter (fun name ->
          let rel = if rel_prefix = "" then name else rel_prefix ^ "/" ^ name in
          let path = Filename.concat dir name in
          if not (excluded path) && not (Hashtbl.mem c_tbl rel) then
            add_c ~allow_override:false rel path
          else Ok ())
    end else Ok ()
  in
  let* () =
    Result_list.iter (fun rel_c ->
      let rel_str = Rel_path.to_string rel_c in
      let full = Rel_path.resolve ~root rel_c in
      match (Unix.lstat full).st_kind with
      | Unix.S_DIR ->
          files_under ~accept:has_c_or_h_suffix full
          |> Result_list.iter (fun (inner_rel, p) ->
              let staged_rel = if rel_str = "." then inner_rel else rel_str ^ "/" ^ inner_rel in
              add_c ~allow_override:false staged_rel p)
      | Unix.S_REG ->
          let* () = add_c ~allow_override:false rel_str full in
          let parent_rel =
            let d = Filename.dirname rel_str in
            if d = "." then "" else d
          in
          collect_sibling_headers parent_rel (Filename.dirname full)
      | _ -> Error ("unsupported c_source entry: " ^ full)
      | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Error ("missing c_source: " ^ full))
      manifest.c_sources
  in
  let* () =
    Result_list.iter (fun directory ->
      let rel = Rel_path.to_string directory in
      let* full = resolve_dir ~label:"c_include" rel in
      files_under ~accept:(fun name -> Filename.check_suffix name ".h") full
      |> Result_list.iter (fun (name, path) ->
          let key = if rel = "." then name else Filename.concat rel name in
          if Hashtbl.mem c_tbl key then Ok () else add_c ~allow_override:false key path))
      manifest.c_port.include_dirs
  in
  let* () =
    Result_list.iter (fun dir ->
      walk_sources ~accept:(fun name -> has_ocaml_suffix name || has_c_or_h_suffix name) dir
      |> Result_list.iter (fun (rel, p) ->
          if has_ocaml_suffix p then add_ocaml ~allow_override:true p
          else add_c ~allow_override:true rel p))
      overlays
  in
  let* link_objects = Result_list.map (resolve_regular ~label:"link_object") manifest.link_objects in
  let pairs = Hashtbl.fold (fun key path acc -> (key, path) :: acc) in
  let ocaml_pairs = pairs ocaml_tbl [] and c_pairs = pairs c_tbl [] in
  let all_pairs = List.sort (fun (a, _) (b, _) -> String.compare a b) (ocaml_pairs @ c_pairs) in
  Ok (all_pairs, link_objects)

type pkg_event =
  | Pkg_compiling of int
  | Pkg_unit of int * Pkg_compile.event

type prepared_pack = {
  pack : pack;
  hit : bool;
  compiled : int;
  elapsed : float;
}

let short_path ~root path =
  let strip prefix path =
    let prefix = if String.ends_with ~suffix:Filename.dir_sep prefix then prefix else prefix ^ Filename.dir_sep in
    if String.starts_with ~prefix path then
      Some (String.sub path (String.length prefix) (String.length path - String.length prefix))
    else None
  in
  match strip root path with
  | Some rel -> rel
  | None -> Option.value ~default:path (strip (realpath_or_self root) path)

let path_pkg_fingerprint_key ~tools ~scope ~rewriter ~c_port_fields
    (pkg : Pkg_project.path_package) files link_objects =
  let m = pkg.path_manifest in
  let hasher = Digest_index.file tools.Pkg_toolchain.index in
  let* file_fields = Result_list.map (fun (rel_name, disk_path) ->
    let+ d = hasher disk_path in
    ["source_path", rel_name; "file:" ^ rel_name, Sha256.to_hex d]) files in
  let* obj_fields = Result_list.map (fun obj ->
    let+ d = hasher obj in "link_object", Sha256.to_hex d) link_objects in
  let fields =
    [ "toolchain", Sha256.to_hex tools.Pkg_toolchain.fingerprint;
      "path_pkg", Package_name.to_string pkg.path_pkg_name;
      "wrapping", (match m.wrapping with Flat -> "false" | Wrapped w -> w) ]
    @ List.map (fun e -> "export", e) (List.sort String.compare m.exports)
    @ List.map (fun dir -> "c_include", Rel_path.to_string dir) m.c_port.include_dirs
    @ c_port_fields
    @ Option.fold ~none:[] ~some:Pkg_compile.Rewriter.cache_fields rewriter
    @ List.concat file_fields
    @ obj_fields
    @ Build_cache.digest_fields "dependency" scope.Pkg_compile.package_keys
  in
  Ok (Build_cache.key fields)

let select_packs ~dependencies packs roots =
  let prior_sources =
    List.fold_right (fun pack sources -> Packages.add (dep_name pack.source) pack.source sources)
      packs Packages.empty
  in
  let expand name rest =
    match Packages.find_opt name prior_sources with
    | Some source -> dependencies source @ rest
    | None -> rest
  in
  let needed = Reachable_packages.collect ~expand roots in
  List.filter (fun pack -> Package_names.mem (dep_name pack.source) needed) packs

let prepare_package_task tools ~vendor ~held ?leases ~prior ~dependencies ~rewriter source =
  let selected = select_packs ~dependencies prior (dependencies source) in
  let scope = package_scope selected in
  let port = dep_c_port source in
  let* native = Pkg_c_port.resolve ?sysroot:tools.Pkg_toolchain.sysroot
      ~target:tools.target ~package:(dep_name_str source) port in
  let c_port_fields =
    List.map (fun flag -> "cflag", flag) native.cflags
    @ List.map (fun flag -> "ldflag", flag) native.ldflags in
  let* key, extra_objects, stage_inputs =
    match source with
    | Vendored recipe ->
        let key =
          Build_cache.key (["toolchain", Sha256.to_hex tools.Pkg_toolchain.fingerprint;
                              "recipe", print_snapshot [recipe]]
              @ c_port_fields
              @ Option.fold ~none:[] ~some:Pkg_compile.Rewriter.cache_fields rewriter
              @ Build_cache.digest_fields "dependency" scope.package_keys)
        in
        let stage_inputs () =
          let source_root = Filename.concat vendor (dep_name_str source) in
          Ok (List.map (fun item ->
            Comp_input.name item, Rel_path.resolve ~root:source_root (Comp_input.source item))
            recipe.files)
        in
        Ok (key, [], stage_inputs)
    | Path_pkg pkg ->
        let* files, link_objects = collect_manifest_inputs ~root:pkg.path_root pkg.path_manifest in
        let* key = path_pkg_fingerprint_key ~tools ~scope ~rewriter ~c_port_fields pkg files link_objects in
        Ok (key, link_objects, fun () -> Ok files)
  in
  let store = Filename.concat tools.cache "pkg" in
  Option.iter (fun r -> r := Build_cache.acquire_lease ~store ~key :: !r) leases;
  let finish_pack ~hit ~compiled ~elapsed directory =
    let units = read_file (Filename.concat directory "units") |> String.split_on_char '\n'
                |> List.filter (fun unit -> unit <> "") in
    let archive = package_archive directory source in
    let+ outputs = Build_cache.fingerprints ~hasher:(Digest_index.hasher tools.index) [archive; archive ^ ".opt"] in
    let id = Build_cache.key (("recipe", Sha256.to_hex key) :: outputs) in
    { pack = {source; id; directory; archive; extra_objects; ldflags = native.ldflags; units};
      hit; compiled; elapsed }
  in
  let hasher = Digest_index.hasher tools.Pkg_toolchain.index in
  match Build_cache.peek ~hasher ~store ~key () with
  | Some entry ->
      let+ prepared = finish_pack ~hit:true ~compiled:0 ~elapsed:0.0 entry.directory in
      `Ready prepared
  | None ->
      Ok (`Run (fun report ->
        let started = Unix.gettimeofday () in
        let compiled_count = ref 0 in
        let* entry = Build_cache.ensure ~hasher ~store ~key (fun directory ->
          let* staged_pairs = stage_inputs () in
          with_temp_dir (Printf.sprintf "ocpkg-package-%d-" (Unix.getpid ())) (fun staging ->
            let files = List.map (fun (staged_name, disk_source) ->
                let target = Filename.concat staging staged_name in
                mkdir_p (Filename.dirname target);
                clone_file ~src:disk_source ~dst:target;
                target, disk_source) staged_pairs in
            let source_path path =
              match List.assoc_opt path files, source with
              | Some original, Path_pkg pkg -> short_path ~root:pkg.path_root original
              | Some original, Vendored _ -> original
              | None, Path_pkg pkg -> "aliases/" ^ Filename.basename path
              | None, Vendored _ -> path
            in
            let files = List.map fst files in
            let sources = module_sources files in
            let c_sources = native_sources files in
            let include_flags = Pkg_c_port.include_flags ~root:staging port in
            let extra_cflags =
              match source with
              | Vendored _ -> include_flags @ native.cflags
              | Path_pkg _ -> ("-I" ^ staging) :: (include_flags @ native.cflags)
            in
            let cache = match source with
              | Vendored _ -> None
              | Path_pkg _ -> Some (Filename.concat tools.cache "path-unit")
            in
            report (Pkg_compiling (List.length sources + List.length c_sources));
            let stage_objects = match source with Path_pkg _ -> true | Vendored _ -> false in
            let* output =
              Pkg_compile.compile ~tools ~scope ~wrapping:(dep_wrapping source) ~exports:(dep_exports source)
                ?cache ?rewriter ~source_path ~cflags:extra_cflags ~held ~stage_objects ?leases
                ~on_event:(fun total ev -> report (Pkg_unit (total, ev)))
                ~sources ~c_sources ~directory ()
            in
            compiled_count := output.compiled;
            let archive = package_archive directory source in
            let* () = Pkg_toolchain.archive tools archive output.objects in
            let units = List.map (fun obj -> Filename.remove_extension obj ^ ".opt") output.objects
                        |> List.filter Sys.file_exists in
            Export_summary.write_archive ~archive ~units;
            write_file (Filename.concat directory "units") (String.concat "\n" output.units);
            (* The generated alias source is only needed while compiling the units. *)
            rm_rf (Filename.concat directory "aliases");
            Ok ())) in
        let elapsed = Unix.gettimeofday () -. started in
        finish_pack ~hit:entry.hit ~compiled:!compiled_count ~elapsed entry.directory))

let prepare_dependencies tools ~vendor ~held ?leases ~dependencies ~rewriters sources =
  let sources = Array.of_list sources in
  let n = Array.length sources in
  if n = 0 then Ok []
  else begin
    let index_by_name = Hashtbl.create n in
    Array.iteri (fun i source -> Hashtbl.replace index_by_name (dep_name source) i) sources;
    let deps i =
      List.filter_map (fun dep -> Hashtbl.find_opt index_by_name dep) (dependencies sources.(i))
    in
    let child_held = Pkg_parallel.Pool.jobs tools.Pkg_toolchain.pool > 1 && not Sys.win32 in
    let scope = Pkg_progress.start_scope tools.progress ~prefix:"deps" ~total:n in
    let unit_done = Array.make n 0 in
    let done_count = ref 0 in
    let on_event i = function
      | Pkg_compiling _ ->
          let name = dep_name_str sources.(i) in
          Pkg_progress.task_started scope ~id:i ~name
      | Pkg_unit (total, ev) ->
          let name = dep_name_str sources.(i) in
          let path = match ev with
            | Pkg_compile.Start (_, p) -> p
            | Pkg_compile.Finish (_, p, _) ->
                unit_done.(i) <- unit_done.(i) + 1;
                p
          in
          Pkg_progress.task_detail scope ~id:i
            (Printf.sprintf "%s (%d/%d %s)" name unit_done.(i) total (Filename.basename path))
    in
    let on_done i (prepared : prepared_pack) =
      incr done_count;
      let name = dep_name_str sources.(i) in
      let milestone =
        if prepared.hit then None
        else
          Some (Printf.sprintf "[deps %d/%d] Built %s (%d units, %s)"
                  !done_count n name prepared.compiled (Pkg_progress.format_duration prepared.elapsed))
      in
      Pkg_progress.task_finished ?milestone ~id:i ~cached:prepared.hit scope
    in
    let prepare i results =
      let prior =
        Array.fold_left (fun acc item ->
          match item with Some p -> p.pack :: acc | None -> acc) [] results
        |> List.rev
      in
      let source = sources.(i) in
      let rewriter = Packages.find_opt (dep_name source) rewriters in
      prepare_package_task tools ~vendor ~held:child_held ?leases ~prior ~dependencies ~rewriter source
    in
    let res =
      Pkg_parallel.run_dag ~pool:tools.pool ~held ~index:tools.index
        ~on_event ~on_done ~deps ~prepare n
    in
    Pkg_progress.end_scope scope;
    Result.map (fun arr -> Array.to_list arr |> List.map (fun p -> p.pack)) res
  end

let package_objects pack =
  files_with_extensions pack.directory [".o"]
  @ files_with_extensions (Filename.concat pack.directory "private") [".o"]

let resolve_root_inputs (workspace : Pkg_project.t) selected_test =
  let manifest = workspace.manifest in
  let root = workspace.root in
  let* pairs, link_objects = collect_manifest_inputs ~root manifest in
  let here = Rel_path.resolve ~root in
  let entry_path path = realpath_or_self (resolve_relative ~root path) in
  let paths = List.map (fun (_, path) -> realpath_or_self path) pairs in
  let ocaml_sources = module_sources paths and c_inputs = List.filter has_c_or_h_suffix paths in
  let interfaces = List.map here manifest.public_mli in
  let entry, project =
    match selected_test with
    | None -> Option.map entry_path manifest.entry, ocaml_sources
    | Some (test : test) ->
        let excluded path = is_excluded ~root manifest.excludes path in
        let only_library = match manifest.entry with
          | None -> ocaml_sources
          | Some entry -> List.filter (fun source -> source <> entry_path entry) ocaml_sources in
        let test_files =
          match test.source_dir with
          | None -> []
          | Some source_dir ->
              walk_sources ~accept:has_ocaml_suffix (resolve_relative ~root source_dir)
              |> List.filter (fun (_, p) -> not (excluded p))
              |> List.map (fun (_, path) -> realpath_or_self path)
        in
        Some (entry_path test.entry), only_library @ test_files
  in
  let seen = Hashtbl.create (List.length project) in
  let add path =
    if Hashtbl.mem seen path || Some path = entry then false
    else (Hashtbl.add seen path (); true)
  in
  Ok (List.filter add (project @ List.map realpath_or_self interfaces) @ Option.to_list entry,
      c_inputs, link_objects)

let inputs (workspace : Pkg_project.t) selected_test =
  match resolve_root_inputs workspace selected_test with
  | Ok (sources, _, _) -> sources
  | Error _ -> []

let output_name tools kind name =
  match kind with
  | Exe -> if tools.Pkg_toolchain.target.os = Windows then name ^ ".exe" else name
  | Static -> "lib" ^ name ^ ".a"
  | Ppx -> assert false
  | Shared ->
      let ext = match tools.target.os with
        | Darwin | Ios | Ios_sim -> ".dylib"
        | Windows -> ".dll"
        | Linux | Android -> ".so"
      in
      "lib" ^ name ^ ext

let entry_point tools ?leases store modules =
  let key = Build_cache.key (["toolchain", Sha256.to_hex tools.Pkg_toolchain.fingerprint; "entry", "1"]
      @ List.map (fun name -> "module", name) modules) in
  Option.iter (fun r -> r := Build_cache.acquire_lease ~store ~key :: !r) leases;
  Build_cache.ensure_file ~hasher:(Digest_index.hasher tools.Pkg_toolchain.index) ~store ~key "entry.o" (fun obj ->
    let ssa = Filename.remove_extension obj ^ ".ssa" in
    let entry = Codegen.entry_point modules in
    Out_channel.with_open_bin ssa (fun channel ->
      Qbe_il.emit_module (output_string channel) { funcs = [entry]; datas = [] });
    let+ () = Pkg_toolchain.assemble tools ssa obj in
    Sys.remove ssa)

let link_ppx_driver (tools : Pkg_toolchain.t) ~held packs =
  let store = Filename.concat tools.cache "ppx" in
  let key = Build_cache.key
      (["toolchain", Sha256.to_hex tools.fingerprint; "ppx_driver", "1"]
       @ List.map (fun pack -> "package", Sha256.to_hex pack.id) packs) in
  let* executable =
    Build_cache.ensure_file ~hasher:(Digest_index.hasher tools.index) ~store ~key "ppx_driver" (fun output ->
      with_temp_dir ~temp_dir:(Filename.dirname output) "build-" (fun work_dir ->
        let source = Filename.concat work_dir "ocpkg_ppx_main.ml" in
        write_file source "let () = Ppxlib.Driver.standalone ()\n";
        let* driver =
          Pkg_compile.compile ~tools ~held ~scope:(package_scope packs) ~wrapping:Flat
            ~exports:[] ~sources:[source] ~c_sources:[] ~directory:work_dir ()
        in
        let modules = List.concat_map (fun pack -> pack.units) packs @ driver.units in
        let* entry = entry_point tools (Filename.concat tools.cache "ppx-entry") modules in
        (* Rewriter initializers register transformations at startup. Link their
           objects directly and include every initializer in the entrypoint. *)
        let objects = List.concat_map package_objects packs in
        let extra_objects = List.concat_map (fun pack -> pack.extra_objects) (List.rev packs) in
        let* runtime = Pkg_toolchain.runtime ~held tools ~include_main:true in
        let internal_objects = Pkg_toolchain.stdlib_link_inputs tools ~archive:true @ runtime in
        let extra_ldflags = List.concat_map (fun pack -> pack.ldflags) (List.rev packs) in
        let+ _ = Linker.link
          { mode = Executable; target = tools.target; toolchain = tools.commands;
            work_dir; output;
            user_objects = entry :: driver.objects @ objects @ extra_objects;
            internal_objects; extra_ldflags; verbose = tools.verbose } in
        ()))
  in
  let+ digest = Digest_index.file tools.index executable in
  executable, digest

let prepare_rewriters ~vendor ~held ~host ~sources ~dependencies =
  let drivers = Hashtbl.create 4 in
  let rec invocation active = function
    | [] -> Ok None
    | declarations ->
        let names = List.map (fun (r : Rewriter.t) -> r.package) declarations
                    |> List.sort_uniq Package_name.compare in
        let* executable, digest = driver active names in
        let args = List.concat_map (fun (r : Rewriter.t) -> r.args) declarations in
        Ok (Some { Pkg_compile.Rewriter.executable; digest; args })
  and driver active names =
    match Hashtbl.find_opt drivers names with
    | Some built -> Ok built
    | None when List.mem names active ->
        Error ("PPX driver dependency cycle: " ^
               String.concat ", " (List.map Package_name.to_string names))
    | None ->
        let* tools = Lazy.force host in
        let* closure = dependency_closure ~sources ~dependencies names in
        let* rewriters = for_packages (names :: active) closure in
        let* packs = prepare_dependencies tools ~vendor ~held ~dependencies ~rewriters closure in
        let+ built = link_ppx_driver tools ~held packs in
        Hashtbl.add drivers names built;
        built
  and for_packages active packages =
    List.fold_left (fun result source ->
      let* rewriters = result in
      let+ selected = invocation active (dep_rewriters source) in
      match selected with
      | Some rewriter -> Packages.add (dep_name source) rewriter rewriters
      | None -> rewriters) (Ok Packages.empty) packages
  in
  let paths () = Hashtbl.fold (fun _ (path, _) acc -> path :: acc) drivers [] |> List.sort String.compare in
  invocation [], for_packages [], paths

let digest_objects index ~work_dir paths =
  let temporary = work_dir ^ Filename.dir_sep in
  Result_list.map (fun path ->
    let file =
      if String.starts_with ~prefix:temporary path then Sha256.file
      else Digest_index.file index in
    let+ digest = file path in "object", Sha256.to_hex digest) paths

let link tools ~workspace ~work_dir ~kind ~output ~user_objects ~internal_objects ~ldflags =
  let mode = match kind with
    | Exe -> Linker.Executable | Static -> Static | Shared -> Shared None | Ppx -> assert false
  in
  let explicit_install_name =
    List.exists (fun flag ->
      String.split_on_char ',' flag |> List.exists (fun part ->
        part = "-install_name" || String.starts_with ~prefix:"-install_name=" part)) ldflags
  in
  let extra_ldflags =
    match kind, tools.Pkg_toolchain.target.os with
    | Shared, (Darwin | Ios | Ios_sim) when not explicit_install_name ->
        ["-Xlinker"; "-install_name"; "-Xlinker"; output] @ ldflags
    | _ -> ldflags
  in
  let* receipt =
    (* Custom flags can load libraries and other files outside the object list. *)
    if kind <> Static && ldflags <> [] then Ok None
    else
      let+ fingerprints = digest_objects tools.index ~work_dir (user_objects @ internal_objects) in
      let key = Build_cache.key
          (["toolchain", Sha256.to_hex tools.Pkg_toolchain.fingerprint;
            "mode", (match kind with Exe -> "exe" | Static -> "static" | Shared -> "shared" | Ppx -> assert false);
            "output", output]
            @ List.map (fun flag -> "ldflag", flag) extra_ldflags @ fingerprints) in
      let link_receipt = Filename.concat workspace.Pkg_project.root ".ocpkg/cache/link" in
      mkdir_p link_receipt;
      Some (Filename.concat link_receipt (Sha256.to_hex key))
  in
  let hit =
    Option.exists (fun receipt ->
      Sys.file_exists receipt &&
      match Unix.lstat output with
      | {Unix.st_kind = Unix.S_REG; _} ->
          let usable =
            if kind <> Exe || Sys.win32 then true
            else match Unix.access output [Unix.X_OK] with
            | () -> true
            | exception Unix.Unix_error ((Unix.EACCES | Unix.ENOENT), _, _) -> false
          in
          usable && (match Digest_index.file tools.index output with
            | Ok digest -> String.trim (read_file receipt) = Sha256.to_hex digest
            | Error _ -> false)
      | _ | exception Unix.Unix_error (Unix.ENOENT, _, _) -> false) receipt
  in
  if hit then Ok output
  else begin
    Pkg_progress.milestone tools.progress (Printf.sprintf "[link] %s" (Filename.basename output));
    mkdir_p (Filename.dirname output);
    let temporary, channel = Filename.open_temp_file ~temp_dir:(Filename.dirname output) ".ocpkg-link-" "" in
    close_out channel;
    Fun.protect ~finally:(fun () -> rm_rf temporary) (fun () ->
      let* _ =
        Linker.link {mode; target = tools.target; toolchain = tools.commands; work_dir;
          output = temporary; user_objects; internal_objects; extra_ldflags; verbose = tools.verbose}
      in
      let+ seal =
        match receipt with
        | None -> Ok None
        | Some receipt ->
            let+ digest = Sha256.file temporary in
            Some (receipt, Sha256.to_hex digest ^ "\n") in
      Unix.rename temporary output;
      Option.iter (fun (receipt, digest) -> write_if_changed receipt digest) seal;
      output)
  end

let app_shims tools ~held ?leases ~parsed scope (workspace : Pkg_project.t) options ~sources ~cache ~output ~compiled_dir =
  let files =
    match workspace.manifest.public_mli, options.emit_header with
    | [], Some _ -> List.filter (fun path -> Filename.check_suffix path ".mli") sources
    | paths, _ -> List.map (Rel_path.resolve ~root:workspace.root) paths
  in
  match files, options.emit_header with
  | [], None -> Ok []
  | [], Some _ -> Error "--emit-header requires at least one .mli input"
  | files, emit_header ->
      let header_output = Option.value ~default:(Filename.remove_extension output ^ ".h") emit_header in
      let header = Filename.basename header_output in
      let interfaces = List.map (fun path -> Pipeline.module_name_of_file path, path) files in
      let include_dirs = compiled_dir :: tools.Pkg_toolchain.stdlib :: scope.Pkg_compile.visible in
      let* digests = Build_cache.fingerprints (files @ files_with_extensions compiled_dir [".cmi"]) in
      let digests = List.map (fun (path, hash) -> Filename.basename path, hash) digests in
      let dependencies = Build_cache.digest_fields "dependency" scope.package_keys in
      let key = Build_cache.key (["toolchain", Sha256.to_hex tools.fingerprint; "bindings", "1"; "header", header]
          @ dependencies @ digests @ List.concat_map (Ppx.Prepared.cache_fields parsed) files) in
      Option.iter (fun r -> r := Build_cache.acquire_lease ~store:cache ~key :: !r) leases;
      let* entry = Build_cache.ensure ~hasher:(Digest_index.hasher tools.Pkg_toolchain.index) ~store:cache ~key (fun directory ->
        let headers = Filename.concat directory "headers" in
        let* generated = C_bindgen.generate_headers ~parsed ~include_dirs ~nopervasives:false ~nostdlib:true
            ~work_dir:directory ~output:(Filename.concat headers header) interfaces in
        let flags = ["-std=c99"] @ Build_mode.cflags ~debug_info:tools.debug_info tools.mode
          @ ["-I" ^ headers] @ Target.pic_flags tools.target @ tools.cflags in
        let run tasks =
          Pkg_parallel.map ~pool:tools.pool ~held
            (List.map (fun compile _report -> compile ()) tasks)
        in
        let+ _ = Linker.compile_many ~run ~verbose:tools.verbose ~work_dir:directory
            tools.commands flags generated.shim_files in
        List.iter Sys.remove generated.shim_files) in
      let destination = Filename.dirname header_output in
      let headers = files_with_extensions (Filename.concat entry.directory "headers") [""] in
      mkdir_p destination;
      let collides path =
        Filename.basename path = Filename.basename output &&
        Sys.file_exists (Filename.dirname output) &&
        Unix.realpath destination = Unix.realpath (Filename.dirname output)
      in
      if List.exists collides headers then Error "the library or executable and its headers need distinct paths"
      else begin
        List.iter (fun path ->
          write_if_changed (Filename.concat destination (Filename.basename path)) (read_file path)) headers;
        Ok (files_with_extensions entry.directory [".o"])
      end

type workspace_dependencies = {
  packs : pack list;
  rewriter : Pkg_compile.Rewriter.t option;
  rewriters : Pkg_compile.Rewriter.t Packages.t;
  driver_paths : string list;
  path_packages : Pkg_project.path_package list;
}

let prepare_workspace_dependencies (tools : Pkg_toolchain.t) ~held ?leases ~apply_root workspace (lock : lock) =
  let vendor = Pkg_project.vendor_dir workspace in
  let* path_packages = Pkg_project.resolve_paths workspace in
  let all = List.map (fun recipe -> Vendored recipe) lock.packages
          @ List.map (fun pkg -> Path_pkg pkg) path_packages in
  let sources =
    List.fold_left (fun sources source -> Packages.add (dep_name source) source sources)
      Packages.empty all
  in
  let dependencies = dep_dependencies sources in
  let* target_closure =
    dependency_closure ~sources ~dependencies (manifest_dependencies sources workspace.manifest)
  in
  let* () =
    match List.find_opt is_rewriter target_closure with
    | Some source -> Error ("use ppx to declare host rewriter " ^ dep_name_str source)
    | None -> Ok ()
  in
  let host = lazy (Pkg_toolchain.prepare ~index:tools.index ~cache:tools.cache ~target:"host"
      ~cflags:[] ~verbose:tools.verbose ~pool:tools.pool ~held ~progress:tools.progress ()) in
  let select_rewriter, rewriters_for_packages, driver_paths =
    prepare_rewriters ~vendor ~held ~host ~sources ~dependencies in
  let* rewriter = if apply_root then select_rewriter workspace.manifest.ppx else Ok None in
  let* rewriters = rewriters_for_packages target_closure in
  let+ packs = prepare_dependencies tools ~vendor ~held ?leases ~dependencies ~rewriters target_closure in
  { packs; rewriter; rewriters; driver_paths = driver_paths (); path_packages }

let with_workers ?pool ?progress (options : options) run =
  let owned_pool, pool =
    match pool with
    | Some p -> None, p
    | None -> let p = Pkg_parallel.Pool.create options.jobs in Some p, p
  in
  let owned_progress, progress =
    match progress with
    | Some p -> None, p
    | None ->
        let p = Pkg_progress.create ~enabled:options.progress ~verbose:options.verbose in
        Some p, p
  in
  Fun.protect ~finally:(fun () ->
    Option.iter Pkg_progress.finish owned_progress;
    Option.iter Pkg_parallel.Pool.close owned_pool) (fun () -> run pool progress)

let with_verified_toolchain ?pool ?progress ~held
    (workspace : Pkg_project.t) (options : options) ~target run =
  with_workers ?pool ?progress options (fun pool progress ->
  let* cache = Pkg_project.cache_dir () in
  Digest_index.with_index ~cache ~workspace:workspace.root ~verify:options.verify_cache (fun index ->
  let* lock = Pkg_project.read_lock workspace in
  let* () = Pkg_vendor.verify ~index ~vendor:(Pkg_project.vendor_dir workspace) lock.packages in
  let* tools = Pkg_toolchain.prepare ~index ~cache ~target
      ~cflags:workspace.manifest.c_port.cflags ~verbose:options.verbose
      ?sysroot:options.sysroot ~mode:options.mode ?debug_info:options.debug_info ~pool ~held ~progress () in
  run tools lock))

let load_workspace_contracts tools ~vendor ~rewriters packs =
  let sources_by_name =
    List.fold_left (fun found pack ->
      Packages.add (dep_name pack.source) pack.source found)
      Packages.empty packs
  in
  let dependencies = dep_dependencies sources_by_name in
  let step acc pack =
    let* acc = acc in
    let name = dep_name pack.source in
    let package = Package_name.to_string name in
    let needed = select_packs ~dependencies packs (dependencies pack.source) in
    let dep_scope = package_scope needed in
    let wrapping = dep_wrapping pack.source in
    let exports = dep_exports pack.source in
    let rewriter = Packages.find_opt name rewriters in
    match pack.source with
    | Path_pkg pkg ->
        let* pairs, _ = collect_manifest_inputs ~root:pkg.path_root pkg.path_manifest in
        let sources = module_sources (List.map snd pairs) in
        let+ store = Library_contracts.load_package ~tools ~scope:dep_scope
          ~wrapping ~exports ?rewriter ~imports:acc ~package ~version:"path"
          ~cmi_dir:pack.directory ~sources ()
        in
        Library_contracts.merge acc store
    | Vendored recipe ->
        let src_root = Pkg_vendor.path_for vendor recipe in
        let pack_dir, pack_digest = match recipe.contract_pack with
          | Some cp -> Some (Pkg_vendor.contract_pack_path vendor recipe), Some (Sha256.to_hex cp.digest)
          | None -> None, None
        in
        with_temp_dir "ocpkg-dep-src-" (fun staging ->
          let staged_files =
            List.filter_map (fun item ->
              let unit_name = Comp_input.name item in
              if has_ocaml_suffix unit_name then
                let src = Rel_path.resolve ~root:src_root (Comp_input.source item) in
                let dst = Filename.concat staging unit_name in
                clone_file ~src ~dst;
                Some dst
              else None) recipe.files
          in
          let+ store = Library_contracts.load_package ~tools ~scope:dep_scope
            ~wrapping ~exports ?rewriter ~imports:acc ~package ~version:recipe.package.version
            ?pack_digest ?pack_dir ~cmi_dir:pack.directory ~sources:staged_files ()
          in
          Library_contracts.merge acc store)
  in
  List.fold_left step (Ok Library_contracts.empty) packs

(* A root without contracts can still call a library with preconditions.
   Avoid staging and typing the dependency graph on ordinary builds that
   have none. This is only a fast negative filter, not a contract parser. *)
let has_requirements ~vendor packs =
  let mentions path = Proof_diagnostics.may_have_requirements (read_file path) in
  let has_pack recipe =
    if recipe.contract_pack = None then false else
    let dir = Pkg_vendor.contract_pack_path vendor recipe in
    Array.exists (fun name -> Filename.check_suffix name ".mlc" &&
      mentions (Filename.concat dir name)) (Sys.readdir dir)
  in
  let rec scan = function
    | [] -> Ok false
    | pack :: rest ->
        let* found = match pack.source with
          | Path_pkg pkg ->
              let+ files, _ = collect_manifest_inputs ~root:pkg.path_root pkg.path_manifest in
              List.exists (fun (_, path) -> Filename.check_suffix path ".mli" && mentions path) files
          | Vendored recipe ->
              let root = Pkg_vendor.path_for vendor recipe in
              Ok (has_pack recipe || List.exists (fun item ->
                Filename.check_suffix (Comp_input.name item) ".mli" &&
                mentions (Rel_path.resolve ~root (Comp_input.source item))) recipe.files)
        in
        if found then Ok true else scan rest
  in scan packs

let verification_config tools (workspace : Pkg_project.t) ~rewriters packs mode =
  let imports check =
    let vendor = Pkg_project.vendor_dir workspace in
    let* needed = if Proof_check.needs_imports check then Ok true else has_requirements ~vendor packs in
    if not needed then Ok () else
    let+ store = load_workspace_contracts tools ~vendor ~rewriters packs in
    Library_contracts.import store check
  in
  let solver () = Proof_solver.create ~root:workspace.root ~timeout_ms:Proof_solver.default_timeout_ms ~export:None in
  Proof_diagnostics.create ~imports ~mode ~bits:63 ~solver ()

let build_target ?pool ?(held = false) ?progress (workspace : Pkg_project.t) (options : options) ~target ~kind selected_test =
  if (kind = Ppx || workspace.manifest.kind = Ppx) && Option.is_none selected_test then
    Error "build a PPX package through a consumer's ppx directive"
  else
  let leases = ref [] in
  Fun.protect ~finally:(fun () -> List.iter Build_cache.release_lease !leases) (fun () ->
  with_verified_toolchain ?pool ?progress ~held workspace options ~target (fun tools lock ->
  let port = workspace.manifest.c_port in
  let* native = Pkg_c_port.resolve ?sysroot:tools.sysroot ~target:tools.target
      ~package:(Package_name.to_string workspace.manifest.project) port in
  let* { packs; rewriter; rewriters; driver_paths; path_packages } =
    prepare_workspace_dependencies tools ~held ~leases ~apply_root:true workspace lock in
  let catalog_exe =
    if workspace.manifest.source_dirs = [] && workspace.manifest.source_files = [] &&
       workspace.manifest.entry = None
    then
      List.find_map (fun pack ->
        if dep_name pack.source = workspace.manifest.project
        then dep_executable pack.source else None) packs
    else None
  in
  let name =
    match selected_test, catalog_exe with
    | Some (test : test), _ -> "test-" ^ Package_name.to_string test.name
    | None, Some executable -> Package_name.to_string executable
    | None, None -> Package_name.to_string workspace.manifest.project
  in
  let output =
    match options.output with
    | Some path -> absolute_path path
    | None ->
        let bin = Filename.concat workspace.root ".ocpkg/bin" in
        let bin =
          if Target.is_host tools.target then bin
          else match tools.target.os, tools.target.arch with
            | Linux, "x86_64" -> Filename.concat bin "linux-amd64"
            | Linux, "arm64" -> Filename.concat bin "linux-arm64"
            | _ -> bin
        in
        Filename.concat bin (output_name tools kind name)
  in
  let root = Filename.concat workspace.root ".ocpkg" in
  mkdir_p root;
  with_temp_dir ~temp_dir:root "build-" (fun work_dir ->
    let* sources, c_inputs, root_link_objects = resolve_root_inputs workspace selected_test in
    let c_sources = native_sources c_inputs in
    if sources = [] && catalog_exe = None then Error "no OCaml sources in the project"
    else
      let compiled_dir = Filename.concat work_dir "units" in
      let cache = Filename.concat tools.cache "unit" in
      let source_path = short_path ~root:workspace.root in
      let scope = package_scope packs in
      let app_scope = ref None in
      let app_done = ref 0 in
      let app_started = Unix.gettimeofday () in
      let on_event total ev =
        let s = match !app_scope with
          | Some s -> s
          | None ->
              let s = Pkg_progress.start_scope tools.progress ~prefix:"app" ~total in
              app_scope := Some s;
              s
        in
        match ev with
        | Pkg_compile.Start (id, path) ->
            Pkg_progress.task_started s ~id ~name:(short_path ~root:workspace.root path)
        | Pkg_compile.Finish (id, path, cached) ->
            incr app_done;
            let rel = short_path ~root:workspace.root path in
            let milestone =
              if cached then None
              else Some (Printf.sprintf "[%d/%d] Compiled %s" !app_done total rel)
            in
            Pkg_progress.task_finished ?milestone ~id ~cached s
      in
      let wrapping = if Option.is_none selected_test && kind <> Exe then workspace.manifest.wrapping else Flat in
      let exports = if Option.is_none selected_test && kind <> Exe then workspace.manifest.exports else [] in
      let unit_renames =
        if kind <> Exe then []
        else
          let dep_units = List.concat_map (fun pack -> pack.units) packs in
          let entry_path =
            match selected_test with
            | Some test -> Some (realpath_or_self (resolve_relative ~root:workspace.root test.entry))
            | None -> Option.map (fun path -> realpath_or_self (resolve_relative ~root:workspace.root path))
                workspace.manifest.entry
          in
          match entry_path with
          | Some path when List.mem (Pipeline.module_name_of_file path) dep_units ->
              [path, "Ocpkg_entry"]
          | _ -> []
      in
      let* app =
        let debug_prefix_flags =
          if not tools.debug_info then []
          else
            let real = realpath_or_self workspace.root in
            if real <> workspace.root then
              ["-fdebug-prefix-map=" ^ workspace.root ^ "=."; "-fdebug-prefix-map=" ^ real ^ "=."]
            else ["-fdebug-prefix-map=" ^ workspace.root ^ "=."]
        in
        let cflags = Pkg_c_port.include_flags ~root:workspace.root port @ debug_prefix_flags in
        let res =
          Pkg_compile.compile ~tools:{tools with cflags = native.cflags} ~scope ~wrapping ~exports
            ~cache ~cflags ~source_path ~unit_renames ~contracts:options.contracts
            ~verification:(verification_config tools workspace ~rewriters packs options.verification)
            ?rewriter ~held ~leases ~on_event ~sources ~c_sources ~directory:compiled_dir ()
        in
        Option.iter (fun s ->
          let elapsed = Pkg_progress.format_duration (Unix.gettimeofday () -. app_started) in
          let summary = match res with
            | Ok app -> Some (Printf.sprintf "Built %s (%d compiled, %d cached, %s)" name app.compiled app.hits elapsed)
            | Error _ -> None
          in
          Pkg_progress.end_scope ?summary s) !app_scope;
        res
      in
      mkdir_p (Filename.concat root "cache");
      let source_map =
        List.sort_uniq String.compare (sources @ c_sources)
        |> List.map (fun abs -> source_path abs, Tool_json.string abs)
      in
      let manifest_json =
        Tool_json.object_ [
          "worktree", Tool_json.string workspace.root;
          "shared_unit_store", Tool_json.string cache;
          "source_map", Tool_json.object_ source_map;
          "objects", Tool_json.list Tool_json.string app.objects;
        ]
      in
      write_if_changed (Filename.concat root "cache/unit-manifest.json") (manifest_json ^ "\n");
      if tools.verbose then
        Printf.eprintf "%d fresh units, %d cached units\n%!" app.compiled app.hits;
      let* shims = app_shims tools ~held ~leases ~parsed:app.parsed scope workspace options ~sources ~cache ~output ~compiled_dir in
      let modules = List.concat_map (fun pack -> pack.units) packs @ app.units in
      let* entry = match kind with
        | Exe -> let+ obj = entry_point tools ~leases cache modules in [obj]
        | _ -> Ok []
      in
      let archives =
        if kind = Static then List.concat_map package_objects packs
        else List.rev_map (fun pack -> pack.archive) packs
      in
      let extra_objects =
        List.concat_map (fun pack -> pack.extra_objects) (List.rev packs) @ root_link_objects
      in
      let user_objects = entry @ app.objects @ shims @ archives @ extra_objects in
      let include_main = kind = Exe in
      let* runtime = Pkg_toolchain.runtime ~held tools ~include_main in
      let internal_objects = Pkg_toolchain.stdlib_link_inputs tools ~archive:include_main @ runtime in
      let ldflags =
        List.concat_map (fun pack -> pack.ldflags) (List.rev packs)
        @ options.extra_ldflags @ native.ldflags
      in
      let+ built =
        link tools ~workspace ~work_dir ~kind ~output ~user_objects ~internal_objects ~ldflags
      in
      Option.iter (fun dep_raw ->
        let dep_path = absolute_path dep_raw in
        let pack_deps =
          List.concat_map (fun (pkg : Pkg_project.path_package) ->
            let mod_path = Filename.concat pkg.path_root "ocpkg.mod" in
            match collect_manifest_inputs ~root:pkg.path_root pkg.path_manifest with
            | Ok (pairs, objs) -> mod_path :: List.map snd pairs @ objs
            | Error _ -> [mod_path]) path_packages
        in
        let all_deps =
          [ Filename.concat workspace.root "ocpkg.mod";
            Filename.concat workspace.root "ocpkg.lock" ]
          @ sources @ c_inputs @ root_link_objects @ pack_deps @ driver_paths
        in
        let seen = Hashtbl.create 128 in
        let unique_deps =
          List.filter_map (fun p ->
            let p = realpath_or_self p in
            if Hashtbl.mem seen p then None
            else (Hashtbl.add seen p (); Some p)) all_deps
        in
        let escape s =
          let buf = Buffer.create (String.length s) in
          String.iter (function
            | ' ' -> Buffer.add_string buf "\\ "
            | ':' -> Buffer.add_string buf "\\:"
            | '#' -> Buffer.add_string buf "\\#"
            | '$' -> Buffer.add_string buf "$$"
            | c -> Buffer.add_char buf c) s;
          Buffer.contents buf
        in
        mkdir_p (Filename.dirname dep_path);
        let content =
          Printf.sprintf "%s: %s\n" (escape built) (String.concat " " (List.map escape unique_deps))
        in
        write_if_changed dep_path content) options.depfile;
      built)))

let protect f =
  io_result (fun () ->
    try f () with Cmi_format.Error _ as error -> Error (Printexc.to_string error))

let merlin (workspace : Pkg_project.t) =
  protect (fun () ->
    Pkg_project.with_dependencies workspace (fun workspace ->
      let root = workspace.root in
      let state = Filename.concat root ".ocpkg" in
      with_file_lock (Filename.concat state "merlin.lock") (fun () ->
        with_verified_toolchain ~held:false workspace defaults ~target:"host" (fun tools lock ->
          let* {packs; rewriter; rewriters; path_packages; _} =
            prepare_workspace_dependencies tools ~held:false ~apply_root:true workspace lock in
          let* sources, _, _ = resolve_root_inputs workspace None in
          let scope = package_scope packs in
          let manifest = workspace.manifest in
          let wrapping = if manifest.kind = Exe then Flat else manifest.wrapping in
          let hasher = Digest_index.hasher tools.index in
          let* inputs = Build_cache.fingerprints ~hasher sources in
          let key = Build_cache.key
            (["toolchain", Sha256.to_hex tools.fingerprint; "manifest", print_manifest manifest]
             @ inputs @ Build_cache.digest_fields "dependency" scope.package_keys
             @ Option.fold ~none:[] ~some:Pkg_compile.Rewriter.cache_fields rewriter) in
          let cache = Filename.concat state "cache" in
          let shared_units = Filename.concat tools.cache "unit" in
          let* entry = Build_cache.ensure ~hasher ~store:(Filename.concat cache "merlin") ~key
            (fun directory ->
              let+ _ = Pkg_compile.compile ~tools ~scope ~wrapping ~exports:manifest.exports
                ~cache:shared_units ~source_path:(short_path ~root) ?rewriter ~sources ~c_sources:[] ~directory () in
              ()) in
          let own = match wrapping with
            | Flat -> [entry.directory], None
            | Wrapped name -> [Filename.concat entry.directory "private"; entry.directory], Some (name ^ "__")
          in
          let visible, open_module = own in
          let scope = {scope with visible = visible @ scope.visible} in
          let vendor = Pkg_project.vendor_dir workspace in
          let pack_sources pack =
            match pack.source with
            | Vendored recipe ->
                let root = Filename.concat vendor (dep_name_str pack.source) in
                Ok (List.map (fun file -> Rel_path.resolve ~root (Comp_input.source file)) recipe.files
                    |> module_sources)
            | Path_pkg pkg ->
                let+ inputs, _ = collect_manifest_inputs ~root:pkg.path_root pkg.path_manifest in
                List.map snd inputs |> module_sources
          in
          let* inventory = Result_list.map (fun pack ->
            let+ files = pack_sources pack in dep_name pack.source, files) packs in
          let files_of packs =
            List.concat_map (fun pack -> List.assoc (dep_name pack.source) inventory) packs in
          let sources_by_name =
            List.fold_left (fun found pkg ->
              Packages.add pkg.Pkg_project.path_pkg_name (Path_pkg pkg) found)
              Packages.empty path_packages in
          let library pack =
            match pack.source with
            | Vendored _ -> None
            | Path_pkg pkg ->
                let name = pkg.path_pkg_name in
                let dependencies = dep_dependencies sources_by_name in
                let needed = select_packs ~dependencies packs (dependencies pack.source) in
                let scope = package_scope (pack :: needed) in
                let scope, open_module = match pkg.path_manifest.wrapping with
                  | Flat -> scope, None
                  | Wrapped name ->
                      match scope.hidden with
                      | private_dir :: hidden ->
                          {scope with visible = private_dir :: scope.visible; hidden}, Some (name ^ "__")
                      | [] -> assert false
                in
                Some (Pkg_merlin.create ~root:pkg.path_root ~stdlib:tools.stdlib
                  ~sources:(List.assoc name inventory) ~dependency_sources:(files_of needed)
                  ~scope ?open_module ?rewriter:(Packages.find_opt name rewriters) ())
          in
          let app = Pkg_merlin.create ~root ~sources ~dependency_sources:(files_of packs)
            ~stdlib:tools.stdlib ~scope ?open_module ?rewriter () in
          Pkg_merlin.write (app :: List.filter_map library packs)))))

let build_xcframework (workspace : Pkg_project.t) options =
  let name = Package_name.to_string workspace.manifest.project in
  let default = Filename.concat workspace.root (".ocpkg/bin/" ^ name ^ ".xcframework") in
  let output = Option.value ~default options.output in
  let output = absolute_path output in
  mkdir_p (Filename.dirname output);
  with_temp_dir ~temp_dir:(Filename.dirname output) ".xcframework-" (fun temporary ->
    let sources = inputs workspace None in
    let headers = workspace.manifest.public_mli <> [] || options.emit_header <> None ||
      List.exists (fun path -> Filename.check_suffix path ".mli") sources in
    let header_basename = Option.fold ~none:(name ^ ".h") ~some:Filename.basename options.emit_header in
    let slice_spec = [("ios-arm64", "device"); ("ios-sim-arm64", "simulator")] in
    with_workers options (fun pool progress ->
    let parallel_slices = Pkg_parallel.Pool.jobs pool >= 2 && not Sys.win32 in
    let slice_progress =
      if parallel_slices then Pkg_progress.create ~enabled:false ~verbose:options.verbose
      else progress
    in
    let slice target name =
      let path = Filename.concat temporary (name ^ ".a") in
      let directory = if headers then Some (Filename.concat temporary name) else None in
      let emit_header = Option.map (fun dir -> Filename.concat dir header_basename) directory in
      let options = {options with output = Some path; emit_header} in
      let+ library =
        build_target ~pool ~held:parallel_slices ~progress:slice_progress
          workspace options ~target ~kind:Static None
      in
      { Linker.Xcframework_slice.library; headers = directory }
    in
    let* slices =
      if parallel_slices then begin
        let scope = Pkg_progress.start_scope progress ~prefix:"xcframework" ~total:2 in
        let tasks =
          List.map (fun (target, slice_name) ->
            fun _report -> slice target slice_name) slice_spec
        in
        let res =
          Pkg_parallel.map ~pool ~held:false
            ~on_start:(fun i ->
              let target, _ = List.nth slice_spec i in
              Pkg_progress.task_started scope ~id:i ~name:target)
            ~on_done:(fun i _ ->
              let target, _ = List.nth slice_spec i in
              Pkg_progress.task_finished
                ~milestone:(Printf.sprintf "[xcframework %d/2] Built %s" (i + 1) target)
                ~id:i ~cached:false scope)
            tasks
        in
        Pkg_progress.end_scope scope;
        res
      end else
        let* device = slice "ios-arm64" "device" in
        let+ simulator = slice "ios-sim-arm64" "simulator" in
        [device; simulator]
    in
    let device = List.hd slices in
    let product = Filename.concat temporary "product" in
    Unix.mkdir product 0o700;
    let staged = Filename.concat product (Filename.basename output) in
    let* _ = Linker.xcframework ~verbose:options.verbose ~output:staged slices in
    let previous = Filename.concat temporary ".previous" in
    let had_previous = Sys.file_exists output in
    if had_previous && not (Sys.file_exists (Filename.concat output "Info.plist")) then
      Error ("output is not an XCFramework: " ^ output)
    else begin
      if had_previous then Unix.rename output previous;
      (try Unix.rename staged output with error ->
        if had_previous then Unix.rename previous output;
        raise error);
      (match options.emit_header, device.headers with
       | Some destination, Some directory ->
           mkdir_p (Filename.dirname destination);
           Array.iter (fun file ->
             write_if_changed (Filename.concat (Filename.dirname destination) file)
               (read_file (Filename.concat directory file))) (Sys.readdir directory)
       | _ -> ());
      Ok output
    end))

let select_tests (workspace : Pkg_project.t) selectors =
  let tests = workspace.manifest.tests in
  Result_list.map (fun name ->
    List.find_opt (fun (test : test) -> Package_name.to_string test.name = name) tests
    |> Option.to_result ~none:("unknown test: " ^ name)) selectors

let executable_target command = function
  | Product.Native {target; kind = None | Some Exe} -> Ok target
  | Native {kind = Some (Shared | Static | Ppx); _} | Xcframework ->
      Error (command ^ " requires an executable target")

let build workspace options =
  protect (fun () ->
    Pkg_project.with_dependencies workspace (fun workspace ->
      match options.test_name with
      | Some name ->
          let* target = executable_target "--test" options.product in
          let* selected = select_tests workspace [name] in
          build_target workspace options ~target ~kind:Exe (Some (List.hd selected))
      | None ->
          match options.product with
          | Xcframework -> build_xcframework workspace options
          | Native {target; kind} ->
              let kind = Option.value ~default:workspace.manifest.kind kind in
              build_target workspace options ~target ~kind None))

let rec copy_tree source destination =
  mkdir_p destination;
  Sys.readdir source |> Array.iter (fun name ->
    let src = Filename.concat source name in
    let dst = Filename.concat destination name in
    match (Unix.lstat src).st_kind with
    | Unix.S_DIR -> copy_tree src dst
    | Unix.S_REG -> Sys_util.clone_file ~src ~dst
    | _ -> ())

let publish (workspace : Pkg_project.t) (options : options) ~into ~names =
  protect (fun () ->
    Pkg_project.with_dependencies workspace (fun workspace ->
      match options.product with
      | Product.Xcframework -> Error "publish requires a native target"
      | Product.Native {target; _} ->
          with_verified_toolchain ~held:false workspace options ~target (fun tools lock ->
          let* { packs; _ } =
            prepare_workspace_dependencies tools ~held:false ~apply_root:false workspace lock in
          let* selected =
            if names = [] then Ok packs
            else Result_list.map (fun name ->
              List.find_opt (fun pack -> dep_name_str pack.source = name) packs
              |> Option.to_result ~none:("unknown package: " ^ name)) names
          in
          let publish_pack pack =
            let destination = Filename.concat into (dep_name_str pack.source) in
            copy_tree pack.directory destination;
            write_if_changed (Filename.concat destination "ldflags")
              (String.concat " " (List.map (fun flag ->
                if String.exists (function ' ' | '\t' | '\'' | '"' | '\\' -> true | _ -> false) flag
                then Filename.quote flag else flag) pack.ldflags));
            destination
          in
          Ok (List.map publish_pack selected))))

let run workspace options args =
  protect (fun () ->
    let* target = executable_target "run" options.product in
    let* output = Pkg_project.with_dependencies workspace (fun workspace ->
      build_target workspace options ~target ~kind:Exe None) in
    Unix.chdir workspace.Pkg_project.root;
    Unix.execv output (Array.of_list (output :: args)))

let test workspace options selectors args =
  protect (fun () ->
      let* target = executable_target "test" options.product in
      let* tests =
        if selectors = [] then Ok workspace.Pkg_project.manifest.tests
        else select_tests workspace selectors
      in
      Unix.chdir workspace.root;
      let rec run passed failed = function
        | [] ->
            Printf.printf "%d passed, %d failed (%d tests)\n%!" passed failed (passed + failed);
            if failed = 0 then Ok () else Error "test failures"
        | test :: rest ->
            let name = Package_name.to_string test.name in
            let result =
              let* path = Pkg_project.with_dependencies workspace (fun workspace ->
                build_target workspace {options with output = None} ~target ~kind:Exe (Some test)) in
              run_cmd ~verbose:options.verbose path args in
            match result with
            | Ok () -> Printf.printf "PASS %s\n%!" name; run (passed + 1) failed rest
            | Error message ->
                Printf.eprintf "FAIL %s: %s\n%!" name message;
                run passed (failed + 1) rest
      in
      run 0 0 tests)

(* Historical source is read with today's toolchain and dependency scope.
   Never follow historical package paths or run a historical build. *)
let inspection_sources (workspace : Pkg_project.t) = function
  | None -> Ok workspace
  | Some root when root = workspace.root -> Ok workspace
  | Some root ->
      let* manifest = parse_manifest (read_file (Filename.concat root "ocpkg.mod")) in
      let deps (m : manifest) = m.snapshot, m.requirements, m.paths, m.replacements, m.ppx in
      let lock root =
        let path = Filename.concat root "ocpkg.lock" in
        if Sys.file_exists path then Some (read_file path) else None in
      if deps manifest <> deps workspace.manifest || lock root <> lock workspace.root then
        Error "cannot compare revisions with different dependencies or locks"
      else
        let tests = List.concat_map (fun (test : test) ->
          test.entry :: Option.to_list test.source_dir) manifest.tests in
        let* () = Result_list.iter (fun path -> let+ _ = Rel_path.of_string path in ())
          (manifest.overlays @ manifest.source_files @ Option.to_list manifest.entry @ tests) in
        Ok {Pkg_project.root; manifest = {manifest with c_sources = []; link_objects = [];
          c_port = C_port.empty}}

let inspect workspace ?verification ?source_root ?on_contracts ?on_test ?(rewrite = Fun.id) ?(interface = fun ~modname:_ _ -> ())
    ?(implementation = fun ~modname:_ _ -> ()) () =
  protect (fun () ->
    Pkg_project.with_dependencies workspace (fun workspace ->
      let options = {defaults with jobs = 1; progress = false} in
      with_verified_toolchain ~held:false workspace options ~target:"host" (fun tools lock ->
        let* {packs; rewriter; rewriters; _} =
          prepare_workspace_dependencies tools ~held:false ~apply_root:true workspace lock in
        let* () = match on_contracts with
          | None -> Ok ()
          | Some visit ->
              let+ store = load_workspace_contracts tools ~vendor:(Pkg_project.vendor_dir workspace)
                ~rewriters packs in
              visit store
        in
        let* workspace = inspection_sources workspace source_root in
        let* sources, _, _ = resolve_root_inputs workspace None in
        let manifest = workspace.manifest in
        let wrapping = if manifest.kind = Exe then Flat else manifest.wrapping in
        let scope = package_scope packs in
        with_temp_dir "ocpkg-check-" (fun directory ->
          let verification = Option.map
            (verification_config tools workspace ~rewriters packs) verification in
          let* () = Pkg_compile.inspect ?verification ~tools ~scope ~wrapping ~exports:manifest.exports
            ?rewriter ~sources ~directory ~rewrite ~interface ~implementation () in
          match on_test with
          | None -> Ok ()
          | Some visit ->
              Result_list.iter (fun (test : test) ->
                let* files, _, _ = resolve_root_inputs workspace (Some test) in
                let extra = List.filter (fun path -> not (List.mem path sources)) files in
                let name = Package_name.to_string test.name in
                let visible = match wrapping with
                  | Flat -> directory :: scope.visible
                  | Wrapped _ -> Filename.concat directory "private" :: directory :: scope.visible in
                with_temp_dir "ocpkg-test-check-" (fun directory ->
                  Pkg_compile.inspect ~tools ~scope:{scope with visible} ~wrapping:Flat ~exports:[]
                    ?rewriter ~sources:extra ~directory ~rewrite ~interface:(fun ~modname:_ _ -> ())
                    ~implementation:(visit ~name) ())) manifest.tests))))
