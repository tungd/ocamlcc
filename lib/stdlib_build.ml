open Sys_util
open Result_syntax

type compiled_unit = {
  prefix : string;
  modname : string;
}

type t =
  | Disabled
  | Unavailable
  | Prebuilt of { directory : string; objects : string list }
  | Compiled of { directory : string; units : compiled_unit list }

type source = {
  filename : string;
  prefix : string;
  flags : string list;
}

let interface_dir = function
  | Disabled | Unavailable -> None
  | Prebuilt { directory; _ } | Compiled { directory; _ } -> Some directory

let archive = function
  | Prebuilt { objects = [archive]; _ } when Filename.check_suffix archive ".a" ->
      Some archive
  | _ -> None

let imports stdlib name =
  match stdlib with
  | Compiled { units; _ } ->
      List.find_map (fun unit ->
        if unit.modname = name then Result.to_option (Export_summary.Intermediate.read ~prefix:unit.prefix)
        else None) units
  | Disabled | Unavailable | Prebuilt _ -> None

let identifier name =
  name <> "" && String.for_all (function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false) name

let unpack path directory =
  let read input =
    let invalid () = failwith ("invalid standard library source bundle: " ^ path) in
    if input_line input <> "occ-stdlib-sources-v1" then invalid ();
    let rec read_sources seen sources =
      match input_line input with
      | exception End_of_file -> List.rev sources
      | header ->
          match String.split_on_char ' ' header with
          | [name; prefix; flags; size] ->
              let base, ext = Filename.remove_extension name, Filename.extension name in
              if not (identifier base && identifier prefix
                      && (ext = ".ml" || ext = ".mli") && not (List.mem name seen))
              then invalid ();
              let size = match int_of_string_opt size with
                | Some size when size >= 0 && size <= in_channel_length input - pos_in input ->
                    size
                | _ -> invalid ()
              in
              let flags = if flags = "-" then [] else String.split_on_char ',' flags in
              let filename = Filename.concat directory name in
              write_if_changed filename (really_input_string input size);
              read_sources (name :: seen) ({ filename; prefix; flags } :: sources)
          | _ -> invalid ()
    in
    read_sources [] []
  in
  try Ok (In_channel.with_open_bin path read) with
  | End_of_file -> Error ("truncated standard library source bundle: " ^ path)
  | Failure msg | Sys_error msg -> Error msg

let compile ?on_step ?(target = Target.detect_host_target ()) ?(mode = Build_mode.Release) ?debug_info ~directory path =
  let debug_info = Build_mode.debug_info mode debug_info in
  let source_dir = Filename.concat directory "src" in
  mkdir_p source_dir;
  let* sources = unpack path source_dir in
  let total = List.length sources in
  let rec units index compiled prefixes = function
    | [] -> Ok (Compiled { directory; units = List.rev compiled })
    | { filename; prefix; flags } :: rest ->
        Option.iter (fun f -> f (index + 1) total (Filename.basename filename)) on_step;
        let has_flag = Fun.flip List.mem flags in
        let prefix = Filename.concat directory prefix in
        let modname = Pipeline.module_name_of_file (prefix ^ ".ml") in
        let request =
          { (Pipeline.Request.create ~filename ~modname) with
            include_dirs = [directory]; output_prefix = Some prefix;
            nopervasives = has_flag "--nopervasives"; nostdlib = true;
            no_alias_deps = has_flag "--no-alias-deps";
            nolabels = has_flag "--nolabels";
            target; mode; debug_info }
        in
        if Filename.check_suffix filename ".mli" then
          let* _ = Pipeline.compile_interface_file request in
          units (index + 1) compiled prefixes rest
        else
          let imports name =
            Option.bind (List.assoc_opt name prefixes) (fun prefix ->
              Result.to_option (Export_summary.Intermediate.read ~prefix))
          in
          let request =
            { request with emit_cmi = not (Sys.file_exists (prefix ^ ".cmi")
                  && Sys.file_exists (Filename.remove_extension filename ^ ".mli"));
              emit_entry = false; stdlib_dir = Some directory; imports;
              export_policy = Seal }
          in
          let* output = Pipeline.compile_file_to ~output:(File (prefix ^ ".ssa")) request in
          let exports = output.exports in
          Export_summary.Intermediate.write ~prefix exports;
          Export_summary.write_unit ~prefix exports;
          units (index + 1) ({ prefix; modname } :: compiled) ((modname, prefix) :: prefixes) rest
  in
  units 0 [] [] sources

let prebuilt directory ~prefer_archive =
  if not (Sys.file_exists (Filename.concat directory "stdlib.cmi")) then None
  else
    let objects =
      match (if prefer_archive then Export_summary.find_archive directory else None) with
      | Some archive -> [archive]
      | None -> files_with_extensions directory [".o"]
    in
    if objects = [] then None else Some (Prebuilt { directory; objects })

let link_inputs ?(parallel = Result_list.map (fun (_, assemble) -> assemble ()))
    ?(mode = Build_mode.Release) ?debug_info ?(cflags = [])
    ~verbose ?qbe ~(target : Target.t) ~toolchain = function
  | Disabled | Unavailable -> Ok []
  | Prebuilt { objects; _ } -> Ok objects
  | Compiled { units; _ } ->
      let cc_flags = Target.pic_flags target @ Build_mode.cflags ?debug_info mode @ cflags in
      let build_unit { prefix; modname } =
        modname, (fun () ->
          let asm = prefix ^ ".s" in
          let obj = prefix ^ ".o" in
          let* () = Linker.emit_assembly ~verbose ~qbe target ~ssa:(prefix ^ ".ssa") ~asm in
          let* () = Linker.compile_source ~verbose toolchain cc_flags asm obj in
          Export_summary.write_unit_object (prefix ^ ".opt");
          Ok obj)
      in
      parallel (List.map build_unit units)

let copy_matching ~extensions src dst =
  Sys.readdir src |> Array.iter (fun name ->
    if List.exists (Filename.check_suffix name) extensions then
      write_file (Filename.concat dst name) (read_file (Filename.concat src name)))

let publish_archive ~verbose (toolchain : Target.Toolchain.t) ~directory ~destination objects =
  let archive = Filename.concat destination "libocamlstdlib.a" in
  let+ () = Linker.update_archive ~verbose toolchain archive objects in
  let opts = List.map (fun obj -> Filename.remove_extension obj ^ ".opt") objects in
  Export_summary.write_archive ~archive ~units:opts;
  copy_matching ~extensions:[".cmi"; ".o"; ".exports"] directory destination

let build_archive ?parallel ?on_step ?(on_compiled = ignore) ?(cflags = [])
    ~mode ~debug_info ~verbose ?qbe ~target ~toolchain ~directory ~destination path =
  let* plan = compile ?on_step ~target ~mode ~debug_info ~directory path in
  on_compiled ();
  let* objects = link_inputs ?parallel ~mode ~debug_info ~cflags ~verbose ?qbe ~target ~toolchain plan in
  publish_archive ~verbose toolchain ~directory ~destination objects

let prepare_cached ?(mode = Build_mode.Release) ?debug_info ?(cflags = [])
    ?cache_dir ?compiler ?qbe ?target ?toolchain ?(verbose = false)
    ~disabled ~prefer_prebuilt ~prefer_archive ~sources ~prebuilt:directory ~work_dir () =
  let debug_info = Build_mode.debug_info mode debug_info in
  if disabled then Ok Disabled
  else
    let allow_prebuilt =
      prefer_prebuilt && (Option.is_some directory || (mode = Build_mode.Release && not debug_info))
    in
    let candidate =
      if allow_prebuilt then
        Option.bind (Target.prebuilt_stdlib directory) (prebuilt ~prefer_archive)
      else None
    in
    match candidate with
    | Some plan -> Ok plan
    | None ->
        match Target.stdlib_sources sources with
        | Some path -> (
            match cache_dir, compiler, target, toolchain with
            | Some cache, Some compiler_bin, Some target, Some tc ->
                let qbe_files, qbe_mode =
                  match qbe with
                  | None -> [], "embedded"
                  | Some qbe_bin -> [qbe_bin], "external"
                in
                let* digests = Build_cache.fingerprints ((compiler_bin :: qbe_files) @ [path]) in
                let key =
                  Build_cache.key
                    (["schema", "1"; "kind", "stdlib";
                      "mode", Build_mode.to_string mode;
                      "debug-info", string_of_bool debug_info;
                      "target", target.Target.name;
                      "qbe-target", target.qbe_target;
                      "qbe-mode", qbe_mode;
                      "cc", tc.Target.Toolchain.cc_prog;
                      "ar", tc.ar_prog]
                    @ List.map (fun f -> "cc-base", f) tc.cc_base_args
                    @ List.map (fun f -> "cflag", f) cflags
                    @ digests)
                in
                let store = Filename.concat cache "stdlib" in
                let* entry =
                  Build_cache.ensure ~store ~key (fun destination ->
                    with_temp_dir (Printf.sprintf "occ-stdlib-cache-%d-" (Unix.getpid ())) (fun work ->
                      build_archive ~mode ~debug_info ~cflags ~verbose ?qbe ~target
                        ~toolchain:tc ~directory:work ~destination path))
                in
                (match prebuilt entry.directory ~prefer_archive with
                | Some plan -> Ok plan
                | None -> Error "corrupt stdlib cache entry")
            | _ -> compile ?target ~mode ~debug_info ~directory:(Filename.concat work_dir "stdlib") path)
        | None -> Ok Unavailable

let prepare ~disabled ~prefer_prebuilt ~prefer_archive ~sources ~prebuilt ~work_dir =
  prepare_cached ~disabled ~prefer_prebuilt ~prefer_archive ~sources ~prebuilt ~work_dir ()
