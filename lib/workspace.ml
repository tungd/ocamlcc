open Ocpkg_format
open Sys_util
open Result_syntax

module Product = struct
  type t = Native of { target : string; kind : kind option } | Xcframework
end

type options = {
  product : Product.t;
  output : string option;
  depfile : string option;
  test_name : string option;
  extra_ldflags : string list;
  single_thread : bool;
  verbose : bool;
  verify_cache : bool;
  emit_header : string option;
  jobs : int;
  progress : bool;
  mode : Build_mode.t;
  debug_info : bool option;
}

let defaults = {
  product = Native {target = "host"; kind = None}; output = None; depfile = None;
  test_name = None; extra_ldflags = []; single_thread = false; verbose = false;
  verify_cache = false; emit_header = None; jobs = Pkg_parallel.default_jobs ();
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
  units : string list;
}

let empty_scope : Pkg_compile.scope =
  {visible = []; hidden = []; archives = []; package_keys = []}

let dep_name = function
  | Vendored recipe -> recipe.package.name
  | Path_pkg pkg -> pkg.path_pkg_name

let dep_name_str source = Package_name.to_string (dep_name source)

module Packages = Map.Make (Package_name)
module Package_set = Set.Make (Package_name)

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
  let rec visit active ((complete, _) as found) name =
    if Package_set.mem name complete then Ok found
    else if Package_set.mem name active then
      Error ("package dependency cycle: " ^ Package_name.to_string name)
    else
      match Packages.find_opt name sources with
      | None -> Error ("missing package: " ^ Package_name.to_string name)
      | Some source ->
          let+ complete, ordered =
            walk (Package_set.add name active) found (dependencies source)
          in
          Package_set.add name complete, source :: ordered
  and walk active found = function
    | [] -> Ok found
    | name :: rest ->
        let* found = visit active found name in
        walk active found rest
  in
  let+ _, ordered = walk Package_set.empty (Package_set.empty, []) roots in
  List.rev ordered

let dep_wrapping = function
  | Vendored recipe -> recipe.wrapping
  | Path_pkg pkg -> pkg.path_manifest.wrapping

let dep_exports = function
  | Vendored recipe -> recipe.exports
  | Path_pkg pkg -> pkg.path_manifest.exports

let dep_cflags = function
  | Vendored recipe -> recipe.cflags
  | Path_pkg pkg -> pkg.path_manifest.cflags

let dep_ldflags = function
  | Vendored recipe -> recipe.ldflags
  | Path_pkg pkg -> pkg.path_manifest.ldflags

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

let module_sources paths =
  List.filter (fun file -> Filename.check_suffix file ".ml" || Filename.check_suffix file ".mli") paths

let has_native_source_suffix name =
  Filename.check_suffix name ".c" || Filename.check_suffix name ".m"

let native_sources paths = List.filter has_native_source_suffix paths
let package_archive directory source = Filename.concat directory ("lib" ^ dep_name_str source ^ ".a")

let resolve_ref ~root raw =
  if Filename.is_relative raw then Filename.concat root raw else raw

let has_ocaml_suffix name =
  Filename.check_suffix name ".ml" || Filename.check_suffix name ".mli"

let has_c_or_h_suffix name =
  has_native_source_suffix name || Filename.check_suffix name ".h"

let walk_tree ~accept ~exclude_dirs ?(skip_dir = fun _ -> false) directory =
  let rec visit prefix acc dir =
    if skip_dir dir then acc
    else
      let names = Sys.readdir dir |> Array.to_list |> List.sort String.compare in
      List.fold_left (fun acc name ->
        if name = "" || name.[0] = '.' || List.mem name exclude_dirs then acc
        else
          let path = Filename.concat dir name in
          let rel = if prefix = "" then name else prefix ^ "/" ^ name in
          match (Unix.lstat path).st_kind with
          | Unix.S_DIR -> visit rel acc path
          | Unix.S_REG when accept name rel -> (rel, path) :: acc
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
  let resolve_regular ~label raw =
    let path = resolve_ref ~root raw in
    match (Unix.lstat path).st_kind with
    | Unix.S_REG -> Ok path
    | _ -> Error (Printf.sprintf "%s requires a regular file: %s" label path)
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
        Error (Printf.sprintf "missing %s: %s" label path)
  in
  let resolve_dir ~label raw =
    let path = resolve_ref ~root raw in
    match (Unix.lstat path).st_kind with
    | Unix.S_DIR -> Ok path
    | _ -> Error (Printf.sprintf "%s is not a directory: %s" label path)
    | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
        Error (Printf.sprintf "missing %s: %s" label path)
  in
  let rec collect_regular_list ~label acc = function
    | [] -> Ok (List.rev acc)
    | raw :: rest ->
        let* p = resolve_regular ~label raw in
        collect_regular_list ~label (p :: acc) rest
  in
  let rec collect_dirs ~label acc = function
    | [] -> Ok (List.rev acc)
    | raw :: rest ->
        let* d = resolve_dir ~label raw in
        collect_dirs ~label (d :: acc) rest
  in
  let ocaml_tbl = Hashtbl.create 32 in
  let c_tbl = Hashtbl.create 32 in
  let add_ocaml ~allow_override disk_path =
    let base = Filename.basename disk_path in
    if Hashtbl.mem ocaml_tbl base && not allow_override then
      Error (Printf.sprintf "duplicate OCaml source unit in %s: %s" pkg_label base)
    else begin
      Hashtbl.replace ocaml_tbl base disk_path;
      Ok ()
    end
  in
  let add_c ~allow_override rel_name disk_path =
    if Hashtbl.mem c_tbl rel_name && not allow_override then
      Error (Printf.sprintf "duplicate C source path in %s: %s" pkg_label rel_name)
    else begin
      Hashtbl.replace c_tbl rel_name disk_path;
      Ok ()
    end
  in
  let excluded path = is_excluded ~root manifest.excludes path in
  let* overlays = collect_dirs ~label:"overlay directory" [] manifest.overlays in
  let overlay_realpaths = List.map Unix.realpath overlays in
  let skip_source_dir path = excluded path || List.mem (Unix.realpath path) overlay_realpaths in
  let* source_dirs =
    collect_dirs ~label:"source directory" [] (List.map Rel_path.to_string manifest.source_dirs)
  in
  let rec iter_result f = function
    | [] -> Ok ()
    | x :: xs -> let* () = f x in iter_result f xs
  in
  let* () =
    iter_result (fun dir ->
      walk_tree ~accept:(fun name _ -> has_ocaml_suffix name) ~exclude_dirs:["vendor"]
        ~skip_dir:skip_source_dir dir
      |> List.filter (fun (_, p) -> not (excluded p))
      |> iter_result (fun (_, p) -> add_ocaml ~allow_override:false p))
      source_dirs
  in
  let* source_files = collect_regular_list ~label:"source_file" [] manifest.source_files in
  let* () = iter_result (fun p -> add_ocaml ~allow_override:false p) source_files in
  let seen_header_dirs = Hashtbl.create 8 in
  let collect_sibling_headers rel_prefix dir =
    if not (Hashtbl.mem seen_header_dirs dir) then begin
      Hashtbl.add seen_header_dirs dir ();
      Sys.readdir dir |> Array.to_list |> List.sort String.compare
      |> List.filter (fun name -> Filename.check_suffix name ".h")
      |> iter_result (fun name ->
          let rel = if rel_prefix = "" then name else rel_prefix ^ "/" ^ name in
          let path = Filename.concat dir name in
          if not (excluded path) && not (Hashtbl.mem c_tbl rel) then
            add_c ~allow_override:false rel path
          else Ok ())
    end else Ok ()
  in
  let* () =
    iter_result (fun rel_c ->
      let rel_str = Rel_path.to_string rel_c in
      let full = Rel_path.resolve ~root rel_c in
      match (Unix.lstat full).st_kind with
      | Unix.S_DIR ->
          walk_tree ~accept:(fun name _ -> has_c_or_h_suffix name) ~exclude_dirs:["vendor"]
            ~skip_dir:skip_source_dir full
          |> List.filter (fun (_, p) -> not (excluded p))
          |> iter_result (fun (inner_rel, p) ->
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
    iter_result (fun dir ->
      let* () =
        walk_tree ~accept:(fun name _ -> has_ocaml_suffix name) ~exclude_dirs:["vendor"] dir
        |> iter_result (fun (_, p) -> add_ocaml ~allow_override:true p)
      in
      walk_tree ~accept:(fun name _ -> has_c_or_h_suffix name) ~exclude_dirs:["vendor"] dir
      |> iter_result (fun (rel, p) -> add_c ~allow_override:true rel p))
      overlays
  in
  let* link_objects = collect_regular_list ~label:"link_object" [] manifest.link_objects in
  let ocaml_pairs = Hashtbl.fold (fun name path acc -> (name, path) :: acc) ocaml_tbl [] in
  let c_pairs = Hashtbl.fold (fun rel path acc -> (rel, path) :: acc) c_tbl [] in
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

let path_pkg_fingerprint_key ~tools ~scope ~rewriter (pkg : Pkg_project.path_package) files link_objects =
  let m = pkg.path_manifest in
  let hasher = Digest_index.file tools.Pkg_toolchain.index in
  let rec digest_pairs acc = function
    | [] -> Ok (List.rev acc)
    | (rel_name, disk_path) :: rest ->
        let* d = hasher disk_path in
        digest_pairs (("file:" ^ rel_name, Sha256.to_hex d) :: ("source_path", disk_path) :: acc) rest
  in
  let rec digest_objs acc = function
    | [] -> Ok (List.rev acc)
    | obj :: rest ->
        let* d = hasher obj in
        digest_objs (("link_object", Sha256.to_hex d) :: acc) rest
  in
  let* file_fields = digest_pairs [] files in
  let* obj_fields = digest_objs [] link_objects in
  let fields =
    [ "toolchain", Sha256.to_hex tools.Pkg_toolchain.fingerprint;
      "path_pkg", Package_name.to_string pkg.path_pkg_name;
      "wrapping", (match m.wrapping with Flat -> "false" | Wrapped w -> w) ]
    @ List.map (fun e -> "export", e) (List.sort String.compare m.exports)
    @ List.map (fun f -> "cflag", f) m.cflags
    @ List.map (fun f -> "ldflag", f) m.ldflags
    @ Option.fold ~none:[] ~some:Pkg_compile.Rewriter.cache_fields rewriter
    @ file_fields
    @ obj_fields
    @ (List.map Sha256.to_hex scope.Pkg_compile.package_keys
       |> List.sort String.compare
       |> List.map (fun key -> "dependency", key))
  in
  Ok (Build_cache.key fields)

let prepare_package_task tools ~vendor ~held ~prior ~dependencies ~rewriter source =
  let rec all_dependencies seen todo =
    match todo with
    | [] -> seen
    | dep :: rest when List.mem dep seen -> all_dependencies seen rest
    | dep :: rest ->
        let next =
          match List.find_opt (fun pack -> dep_name pack.source = dep) prior with
          | Some pack -> dependencies pack.source
          | None -> []
        in
        all_dependencies (dep :: seen) (next @ rest)
  in
  let needed = all_dependencies [] (dependencies source) in
  let selected = List.filter (fun pack -> List.mem (dep_name pack.source) needed) prior in
  let scope = package_scope selected in
  let* key, extra_objects, stage_inputs =
    match source with
    | Vendored recipe ->
        let key =
          Build_cache.key (["toolchain", Sha256.to_hex tools.Pkg_toolchain.fingerprint;
                              "recipe", print_snapshot [recipe]]
              @ Option.fold ~none:[] ~some:Pkg_compile.Rewriter.cache_fields rewriter
              @ (List.map Sha256.to_hex scope.package_keys
                 |> List.sort String.compare
                 |> List.map (fun key -> "dependency", key)))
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
        let* key = path_pkg_fingerprint_key ~tools ~scope ~rewriter pkg files link_objects in
        Ok (key, link_objects, fun () -> Ok files)
  in
  let store = Filename.concat tools.cache "pkg" in
  let finish_pack ~hit ~compiled ~elapsed directory =
    let units = read_file (Filename.concat directory "units") |> String.split_on_char '\n'
                |> List.filter (fun unit -> unit <> "") in
    let archive = package_archive directory source in
    let+ outputs = Build_cache.fingerprints ~hasher:(Digest_index.hasher tools.index) [archive; archive ^ ".opt"] in
    let id = Build_cache.key (("recipe", Sha256.to_hex key) :: outputs) in
    { pack = {source; id; directory; archive; extra_objects; units}; hit; compiled; elapsed }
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
          let staging = Filename.temp_dir
              (Printf.sprintf "ocpkg-package-%d-" (Unix.getpid ())) "" in
          Fun.protect ~finally:(fun () -> rm_rf staging) (fun () ->
            let files = List.map (fun (staged_name, disk_source) ->
                let target = Filename.concat staging staged_name in
                mkdir_p (Filename.dirname target);
                write_file target (read_file disk_source);
                target, disk_source) staged_pairs in
            let source_path path =
              match List.assoc_opt path files, source with
              | Some original, _ -> original
              | None, Path_pkg pkg -> Filename.concat pkg.path_root ("aliases/" ^ Filename.basename path)
              | None, Vendored _ -> path
            in
            let files = List.map fst files in
            let sources = module_sources files in
            let c_sources = native_sources files in
            let extra_cflags = match source with
              | Vendored _ -> dep_cflags source
              | Path_pkg _ -> ("-I" ^ staging) :: dep_cflags source
            in
            let cache = match source with
              | Vendored _ -> None
              | Path_pkg _ -> Some (Filename.concat tools.cache "path-unit")
            in
            report (Pkg_compiling (List.length sources + List.length c_sources));
            let* output =
              Pkg_compile.compile ~tools ~scope ~wrapping:(dep_wrapping source) ~exports:(dep_exports source)
                ?cache ?rewriter ~source_path ~cflags:extra_cflags ~held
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

let prepare_dependencies tools ~vendor ~held ~dependencies ~rewriters sources =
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
      prepare_package_task tools ~vendor ~held:child_held ~prior ~dependencies ~rewriter source
    in
    let res =
      Pkg_parallel.run_dag ~pool:tools.pool ~held ~index:tools.index
        ~on_event ~on_done ~deps ~prepare n
    in
    Pkg_progress.end_scope scope;
    Result.map (fun arr -> Array.to_list arr |> List.map (fun p -> p.pack)) res
  end

let files_with_suffix directory suffix =
  if not (Sys.file_exists directory && Sys.is_directory directory) then []
  else Sys.readdir directory |> Array.to_list |> List.sort String.compare
       |> List.filter (fun name -> Filename.check_suffix name suffix)
       |> List.map (Filename.concat directory)

let package_objects pack =
  files_with_suffix pack.directory ".o"
  @ files_with_suffix (Filename.concat pack.directory "private") ".o"

let resolve_root_inputs (workspace : Pkg_project.t) selected_test =
  let manifest = workspace.manifest in
  let root = workspace.root in
  let* pairs, link_objects = collect_manifest_inputs ~root manifest in
  let here = Rel_path.resolve ~root in
  let ocaml_sources =
    List.filter_map (fun (_, p) -> if has_ocaml_suffix p then Some p else None) pairs
  in
  let c_sources =
    List.filter_map (fun (_, p) -> if has_native_source_suffix p then Some p else None) pairs
  in
  let interfaces = List.map here manifest.public_mli in
  let entry, project =
    match selected_test with
    | None -> Option.map (resolve_ref ~root) manifest.entry, ocaml_sources
    | Some (test : test) ->
        let excluded path = is_excluded ~root manifest.excludes path in
        let only_library = match manifest.entry with
          | None -> ocaml_sources
          | Some entry -> List.filter (fun source -> source <> resolve_ref ~root entry) ocaml_sources in
        let test_files =
          match test.source_dir with
          | None -> []
          | Some source_dir ->
              walk_tree ~accept:(fun name _ -> has_ocaml_suffix name) ~exclude_dirs:["vendor"]
                (resolve_ref ~root source_dir)
              |> List.filter (fun (_, p) -> not (excluded p))
              |> List.map snd
        in
        Some (resolve_ref ~root test.entry), only_library @ test_files
  in
  let seen = Hashtbl.create (List.length project) in
  let add path =
    if Hashtbl.mem seen path || Some path = entry then false
    else (Hashtbl.add seen path (); true)
  in
  Ok (List.filter add (project @ interfaces) @ Option.to_list entry, c_sources, link_objects)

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

let entry_point tools store modules =
  let key = Build_cache.key (["toolchain", Sha256.to_hex tools.Pkg_toolchain.fingerprint; "entry", "1"]
      @ List.map (fun name -> "module", name) modules) in
  let+ entry = Build_cache.ensure ~hasher:(Digest_index.hasher tools.Pkg_toolchain.index) ~store ~key (fun directory ->
    let ssa = Filename.concat directory "entry.ssa" in
    let obj = Filename.concat directory "entry.o" in
    let entry = Codegen.entry_point modules in
    write_file ssa (Qbe_il.to_string {funcs = [entry]; datas = []});
    let+ () = Pkg_toolchain.assemble tools ssa obj in
    Sys.remove ssa) in
  Filename.concat entry.directory "entry.o"

let link_ppx_driver (tools : Pkg_toolchain.t) ~held packs =
  let store = Filename.concat tools.cache "ppx" in
  let key = Build_cache.key
      (["toolchain", Sha256.to_hex tools.fingerprint; "ppx_driver", "1"]
       @ List.map (fun pack -> "package", Sha256.to_hex pack.id) packs) in
  let* entry =
    Build_cache.ensure ~hasher:(Digest_index.hasher tools.index) ~store ~key (fun directory ->
      let work_dir = Filename.temp_dir ~temp_dir:directory "build-" "" in
      Fun.protect ~finally:(fun () -> rm_rf work_dir) (fun () ->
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
        let extra_ldflags = List.concat_map (fun pack -> dep_ldflags pack.source) (List.rev packs) in
        let+ _ = Linker.link
          { mode = Executable; target = tools.target; toolchain = tools.commands;
            work_dir; output = Filename.concat directory "ppx_driver";
            user_objects = entry :: driver.objects @ objects @ extra_objects;
            internal_objects; extra_ldflags; verbose = tools.verbose } in
        ()))
  in
  let executable = Filename.concat entry.directory "ppx_driver" in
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
  let rec collect fields = function
    | [] -> Ok (List.rev fields)
    | path :: rest ->
        let file =
          if String.starts_with ~prefix:temporary path then Sha256.file
          else Digest_index.file index in
        let* digest = file path in
        collect (("object", Sha256.to_hex digest) :: fields) rest
  in
  collect [] paths

let link tools ~workspace ~work_dir ~kind ~output ~user_objects ~internal_objects ~dependency_ldflags =
  let mode = match kind with
    | Exe -> Linker.Executable | Static -> Static | Shared -> Shared None | Ppx -> assert false
  in
  let ldflags = dependency_ldflags @ workspace.Pkg_project.manifest.ldflags in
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
      let link_receipt = Filename.concat workspace.root ".ocpkg/cache/link" in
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

let app_shims tools ~held ~parsed scope (workspace : Pkg_project.t) options ~sources ~cache ~output ~compiled_dir =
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
      let* digests = Build_cache.fingerprints (files @ files_with_suffix compiled_dir ".cmi") in
      let digests = List.map (fun (path, hash) -> Filename.basename path, hash) digests in
      let dependencies =
        List.map Sha256.to_hex scope.package_keys
        |> List.sort String.compare
        |> List.map (fun key -> "dependency", key)
      in
      let key = Build_cache.key (["toolchain", Sha256.to_hex tools.fingerprint; "bindings", "1"; "header", header]
          @ dependencies @ digests @ List.concat_map (Ppx.Prepared.cache_fields parsed) files) in
      let* entry = Build_cache.ensure ~hasher:(Digest_index.hasher tools.Pkg_toolchain.index) ~store:cache ~key (fun directory ->
        let headers = Filename.concat directory "headers" in
        let* generated = C_bindgen.generate_headers ~parsed ~include_dirs ~nopervasives:false ~nostdlib:true
            ~work_dir:directory ~output:(Filename.concat headers header) interfaces in
        let pic = if tools.target.os = Windows then [] else ["-fPIC"] in
        let flags = ["-std=c99"] @ Build_mode.cflags ~debug_info:tools.debug_info tools.mode @ ["-I" ^ headers] @ pic @ tools.cflags in
        let tasks =
          List.mapi (fun index source ->
            fun _report ->
              let base = Filename.chop_extension (Filename.basename source) in
              let object_file = Filename.concat directory (Printf.sprintf "u_%d_%s.o" index base) in
              let+ () = Linker.compile_source ~verbose:tools.verbose tools.commands flags source object_file in
              object_file) generated.shim_files
        in
        let+ _ = Pkg_parallel.map ~pool:tools.pool ~held tasks in
        List.iter Sys.remove generated.shim_files) in
      let destination = Filename.dirname header_output in
      let headers = files_with_suffix (Filename.concat entry.directory "headers") "" in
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
        Ok (files_with_suffix entry.directory ".o")
      end

let short_path ~root path =
  let prefix = if String.ends_with ~suffix:Filename.dir_sep root then root else root ^ Filename.dir_sep in
  if String.starts_with ~prefix path then
    String.sub path (String.length prefix) (String.length path - String.length prefix)
  else path

type workspace_dependencies = {
  packs : pack list;
  rewriter : Pkg_compile.Rewriter.t option;
  driver_paths : string list;
  path_packages : Pkg_project.path_package list;
}

let prepare_workspace_dependencies (tools : Pkg_toolchain.t) ~held ~apply_root workspace (lock : lock) =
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
  let host = lazy (Pkg_toolchain.prepare ~index:tools.index ~cache:tools.cache ~target:"host" ~single_thread:false
      ~cflags:[] ~verbose:tools.verbose ~pool:tools.pool ~held ~progress:tools.progress ()) in
  let select_rewriter, rewriters_for_packages, driver_paths =
    prepare_rewriters ~vendor ~held ~host ~sources ~dependencies in
  let* rewriter = if apply_root then select_rewriter workspace.manifest.ppx else Ok None in
  let* rewriters = rewriters_for_packages target_closure in
  let+ packs = prepare_dependencies tools ~vendor ~held ~dependencies ~rewriters target_closure in
  { packs; rewriter; driver_paths = driver_paths (); path_packages }

let build_target ?pool ?(held = false) ?progress (workspace : Pkg_project.t) (options : options) ~target ~kind selected_test =
  if (kind = Ppx || workspace.manifest.kind = Ppx) && Option.is_none selected_test then
    Error "build a PPX package through a consumer's ppx directive"
  else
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
    Option.iter Pkg_parallel.Pool.close owned_pool) (fun () ->
  let single_thread = options.single_thread || workspace.manifest.single_thread_rc in
  let* cache = Pkg_project.cache_dir () in
  Digest_index.with_index ~cache ~workspace:workspace.root ~verify:options.verify_cache (fun index ->
  let* lock = Pkg_project.read_lock workspace in
  let* () = Pkg_vendor.verify ~index ~vendor:(Pkg_project.vendor_dir workspace) lock.packages in
  let* tools = Pkg_toolchain.prepare ~index ~cache ~target ~single_thread
      ~cflags:workspace.manifest.cflags ~verbose:options.verbose
      ~mode:options.mode ?debug_info:options.debug_info ~pool ~held ~progress () in
  let* { packs; rewriter; driver_paths; path_packages } =
    prepare_workspace_dependencies tools ~held ~apply_root:true workspace lock in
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
    | Some path when Filename.is_relative path -> Filename.concat (Sys.getcwd ()) path
    | Some path -> path
    | None -> Filename.concat workspace.root (".ocpkg/bin/" ^ output_name tools kind name)
  in
  let root = Filename.concat workspace.root ".ocpkg" in
  mkdir_p root;
  let work_dir = Filename.temp_dir ~temp_dir:root "build-" "" in
  Fun.protect ~finally:(fun () -> rm_rf work_dir) (fun () ->
    let* sources, c_sources, root_link_objects = resolve_root_inputs workspace selected_test in
    if sources = [] && catalog_exe = None then Error "no OCaml sources in the project"
    else
      let compiled_dir = Filename.concat work_dir "units" in
      let cache = Filename.concat root "cache/unit" in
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
            | Some test -> Some (resolve_ref ~root:workspace.root test.entry)
            | None -> Option.map (resolve_ref ~root:workspace.root) workspace.manifest.entry
          in
          match entry_path with
          | Some path when List.mem (Pipeline.module_name_of_file path) dep_units ->
              [path, "Ocpkg_entry"]
          | _ -> []
      in
      let* app =
        let res =
          Pkg_compile.compile ~tools ~scope ~wrapping ~exports ~cache ~unit_renames
            ?rewriter ~held ~on_event ~sources ~c_sources ~directory:compiled_dir ()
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
      if tools.verbose then
        Printf.eprintf "%d fresh units, %d cached units\n%!" app.compiled app.hits;
      let* shims = app_shims tools ~held ~parsed:app.parsed scope workspace options ~sources ~cache ~output ~compiled_dir in
      let modules = List.concat_map (fun pack -> pack.units) packs @ app.units in
      let* entry = match kind with
        | Exe -> let+ obj = entry_point tools cache modules in [obj]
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
      let dependency_ldflags =
        List.concat_map (fun pack -> dep_ldflags pack.source) (List.rev packs)
        @ options.extra_ldflags
      in
      let+ built =
        link tools ~workspace ~work_dir ~kind ~output ~user_objects ~internal_objects ~dependency_ldflags
      in
      Option.iter (fun dep_raw ->
        let dep_path =
          if Filename.is_relative dep_raw then Filename.concat (Sys.getcwd ()) dep_raw else dep_raw
        in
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
          @ sources @ c_sources @ root_link_objects @ pack_deps @ driver_paths
        in
        let seen = Hashtbl.create 128 in
        let unique_deps =
          List.filter_map (fun p ->
            let p = try Unix.realpath p with Unix.Unix_error _ -> p in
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
  try f () with
  | Sys_error msg -> Error msg
  | Cmi_format.Error _ as error -> Error (Printexc.to_string error)
  | Unix.Unix_error (code, op, path) ->
      Error (Printf.sprintf "%s %s: %s" op path (Unix.error_message code))

let build_xcframework (workspace : Pkg_project.t) options =
  let name = Package_name.to_string workspace.manifest.project in
  let default = Filename.concat workspace.root (".ocpkg/bin/" ^ name ^ ".xcframework") in
  let output = Option.value ~default options.output in
  let output = if Filename.is_relative output then Filename.concat (Sys.getcwd ()) output else output in
  mkdir_p (Filename.dirname output);
  let temporary = Filename.temp_dir ~temp_dir:(Filename.dirname output) ".xcframework-" "" in
  Fun.protect ~finally:(fun () -> rm_rf temporary) (fun () ->
    let sources = inputs workspace None in
    let headers = workspace.manifest.public_mli <> [] || options.emit_header <> None ||
      List.exists (fun path -> Filename.check_suffix path ".mli") sources in
    let header_basename = Option.fold ~none:(name ^ ".h") ~some:Filename.basename options.emit_header in
    let slice_spec = [("ios-arm64", "device"); ("ios-sim-arm64", "simulator")] in
    let pool = Pkg_parallel.Pool.create options.jobs in
    let progress = Pkg_progress.create ~enabled:options.progress ~verbose:options.verbose in
    Fun.protect ~finally:(fun () -> Pkg_progress.finish progress; Pkg_parallel.Pool.close pool) (fun () ->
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
  let choose value =
    List.find_opt (fun (test : test) -> Package_name.to_string test.name = value) tests
  in
  let rec select chosen = function
    | [] -> Ok (List.rev chosen)
    | name :: rest ->
        match choose name with
        | None -> Error ("unknown test: " ^ name)
        | Some test -> select (test :: chosen) rest
  in
  select [] selectors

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
    | Unix.S_REG -> write_if_changed dst (read_file src)
    | _ -> ())

let publish (workspace : Pkg_project.t) (options : options) ~into ~names =
  protect (fun () ->
    Pkg_project.with_dependencies workspace (fun workspace ->
      match options.product with
      | Product.Xcframework -> Error "publish requires a native target"
      | Product.Native {target; _} ->
          let pool = Pkg_parallel.Pool.create options.jobs in
          let progress =
            Pkg_progress.create ~enabled:options.progress ~verbose:options.verbose in
          Fun.protect ~finally:(fun () ->
            Pkg_progress.finish progress;
            Pkg_parallel.Pool.close pool) (fun () ->
          let single_thread = options.single_thread || workspace.manifest.single_thread_rc in
          let* cache = Pkg_project.cache_dir () in
          Digest_index.with_index ~cache ~workspace:workspace.root
              ~verify:options.verify_cache (fun index ->
          let* lock = Pkg_project.read_lock workspace in
          let* () =
            Pkg_vendor.verify ~index ~vendor:(Pkg_project.vendor_dir workspace)
              lock.packages in
          let* tools =
            Pkg_toolchain.prepare ~index ~cache ~target ~single_thread
              ~cflags:workspace.manifest.cflags ~verbose:options.verbose
              ~mode:options.mode ?debug_info:options.debug_info ~pool ~progress () in
          let* { packs; _ } =
            prepare_workspace_dependencies tools ~held:false ~apply_root:false workspace lock in
          let* selected =
            if names = [] then Ok packs
            else
              let rec find acc requested =
                match requested with
                | [] -> Ok (List.rev acc)
                | name :: rest ->
                    match
                      List.find_opt (fun pack -> dep_name_str pack.source = name) packs
                    with
                    | Some pack -> find (pack :: acc) rest
                    | None -> Error ("unknown package: " ^ name)
              in
              find [] names
          in
          let publish_pack pack =
            let destination = Filename.concat into (dep_name_str pack.source) in
            copy_tree pack.directory destination;
            write_if_changed (Filename.concat destination "ldflags")
              (String.concat " " (dep_ldflags pack.source));
            destination
          in
          Ok (List.map publish_pack selected)))))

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
