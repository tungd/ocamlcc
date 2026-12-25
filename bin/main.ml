(* occ CLI.

   Subcommands:
     occ build [flags] <files...> -o <out>             full driver build
     occ compile [flags] <file.ml> [-o <out.ssa>]      emit QBE IL
     occ compile-embedded <file.ml> [-o <out.c>]      emit C for the embedded runtime
     occ compile-mli [flags] <file.mli> [-o <out.cmi>] emit .cmi
     occ bindgen [flags] <file.mli> [-o <out.h>] [--shim <out.c>]  emit C header + shim
     occ dump-lambda [flags] <file.ml>                 print the Lambda IR *)

open Sys_util.Result_syntax

let usage =
  "usage: occ build [--target t] [--shared|--static|--exe|-c|-S] \
   [--debug|--release] [-g] [-I dir] [--nostdlib] [--nopervasives] [--no-main] \
   [--verification warn|error|off] [--emit-header h] [--cache-dir dir] [--no-cache] [--qbe path] [--cc path] \
   [--sysroot path] [--ppx cmd] [--dsource] [-v] <files...> -o <out>\n\
   \       occ compile [--target t] [-I dir] [--nostdlib] [--nopervasives] [--emit-cmi] \
   [--cmi-prefix p] [--mod] [--emit-opt] [--stdlib-dir dir] \
   [--debug|--release] [-g] [--verification warn|error|off] <file.ml> [-o <out.ssa>]\n\
   \       occ compile-embedded [--verification warn|error|off] [-I dir] [--emit-cmi] [--cmi-prefix p] [--emit-header h] <file.ml> [-o <out.c>]\n\
   \       occ compile-mli [--verification warn|error|off] [-I dir] [--nostdlib] [--nopervasives] \
   <file.mli> [-o <out.cmi>]\n\
   \       occ bindgen [--embedded] [--generated-header <gen.h>] [-I dir] [--nostdlib] [--nopervasives] \
   [--shim <out.c>] <file.mli> [-o <out.h>]\n\
   \       occ archive-opt <archive.a> <unit.opt>...\n\
   \       occ object-opt <unit.opt>\n\
   \       occ dump-lambda [-I dir] [--nostdlib] [--nopervasives] <file.ml>"

type cli_opts = {
  driver : Driver.config;
  open_modules : string list;
  no_alias_deps : bool;
  nolabels : bool;
  emit_cmi : bool;
  emit_opt : bool;
  cmi_prefix : string option;
  is_mod : bool;
  shim_out : string option;
  debug_info : bool option;
  embedded : bool;
  generated_header : string option;
}

let default_opts =
  { driver = Driver.default_config ();
    open_modules = [];
    no_alias_deps = false;
    nolabels = false;
    emit_cmi = false;
    emit_opt = false;
    cmi_prefix = None;
    is_mod = false;
    shim_out = None;
    debug_info = None;
    embedded = false;
    generated_header = None }

let parse_opts args =
  let rec go opts args =
    let driver = opts.driver in
    let go_driver driver rest = go { opts with driver } rest in
    match args with
    | [] ->
        let driver =
          { driver with
            include_dirs = List.rev driver.include_dirs;
            inputs = List.rev driver.inputs;
            ppx = List.rev driver.ppx;
            extra_cflags = List.rev driver.extra_cflags;
            extra_ldflags = List.rev driver.extra_ldflags }
        in
        Ok { opts with driver; open_modules = List.rev opts.open_modules }
    | "-I" :: dir :: rest ->
        go_driver { driver with include_dirs = dir :: driver.include_dirs } rest
    | ("-open" | "--open") :: m :: rest ->
        go { opts with open_modules = m :: opts.open_modules } rest
    | ("-ppx" | "--ppx") :: cmd :: rest ->
        (match Ppx.parse_command cmd with
        | Ok spec -> go_driver { driver with ppx = spec :: driver.ppx } rest
        | Error _ as error -> error)
    | ("-dsource" | "--dsource") :: rest -> go_driver { driver with dump_source = true } rest
    | "--nostdlib" :: rest -> go_driver { driver with nostdlib = true } rest
    | "--nopervasives" :: rest -> go_driver { driver with nopervasives = true } rest
    | "--no-alias-deps" :: rest -> go { opts with no_alias_deps = true } rest
    | "--nolabels" :: rest -> go { opts with nolabels = true } rest
    | "--emit-opt" :: rest -> go { opts with emit_opt = true } rest
    | "--emit-cmi" :: rest -> go { opts with emit_cmi = true } rest
    | "--cmi-prefix" :: p :: rest ->
        go { opts with cmi_prefix = Some p; emit_cmi = true } rest
    | "--mod" :: rest -> go { opts with is_mod = true } rest
    | "--shim" :: path :: rest -> go { opts with shim_out = Some path } rest
    | "--embedded" :: rest -> go { opts with embedded = true } rest
    | "--generated-header" :: path :: rest ->
        go { opts with generated_header = Some path } rest
    | "--verification" :: value :: rest ->
        let* verification = Proof_diagnostics.Mode.parse value in
        go_driver {driver with verification} rest
    | "--target" :: t :: rest -> go_driver { driver with target = Some t } rest
    | "--shared" :: rest ->
        go_driver { driver with kind = Some Driver.Kind_shared } rest
    | "--static" :: rest ->
        go_driver { driver with kind = Some Driver.Kind_static } rest
    | "--exe" :: rest -> go_driver { driver with kind = Some Driver.Kind_exe } rest
    | "-c" :: rest -> go_driver { driver with kind = Some Driver.Kind_obj } rest
    | ("-S" | "--emit-asm") :: rest ->
        go_driver { driver with kind = Some Driver.Kind_asm } rest
    | "--no-main" :: rest -> go_driver { driver with no_main = true } rest
    | "--emit-header" :: p :: rest ->
        go_driver { driver with emit_header = Some p } rest
    | "--qbe" :: p :: rest -> go_driver { driver with qbe_path = Some p } rest
    | "--cc" :: p :: rest -> go_driver { driver with cc_path = Some p } rest
    | "--ar" :: p :: rest -> go_driver { driver with ar_path = Some p } rest
    | "--sysroot" :: p :: rest -> go_driver { driver with sysroot = Some p } rest
    | "--runtime-dir" :: p :: rest ->
        go_driver { driver with runtime_dir = Some p } rest
    | "--runtime-objects-dir" :: p :: rest ->
        go_driver { driver with prebuilt_rt_dir = Some p } rest
    | "--stdlib-dir" :: p :: rest ->
        go_driver { driver with prebuilt_stdlib_dir = Some p } rest
    | "--work-dir" :: p :: rest -> go_driver { driver with work_dir = Some p } rest
    | ("--debug" | "-O0") :: rest -> go_driver { driver with mode = Build_mode.Debug } rest
    | ("--release" | "-O2") :: rest -> go_driver { driver with mode = Build_mode.Release } rest
    | "-g" :: rest -> go { opts with debug_info = Some true } rest
    | "-g0" :: rest -> go { opts with debug_info = Some false } rest
    | "--cache-dir" :: p :: rest -> go_driver { driver with cache_dir = Some p } rest
    | "--no-cache" :: rest -> go_driver { driver with no_cache = true } rest
    | "--cflags" :: f :: rest ->
        go_driver { driver with extra_cflags = f :: driver.extra_cflags } rest
    | "--ldflags" :: f :: rest ->
        go_driver { driver with extra_ldflags = f :: driver.extra_ldflags } rest
    | ("-v" | "--verbose") :: rest -> go_driver { driver with verbose = true } rest
    | "-o" :: path :: rest -> go_driver { driver with output = Some path } rest
    | arg :: _ when String.length arg > 0 && arg.[0] = '-' ->
        Error (Printf.sprintf "unknown flag: %s" arg)
    | file :: rest -> go_driver { driver with inputs = file :: driver.inputs } rest
  in
  go default_opts args

let resolve_debug_info opts = Build_mode.debug_info opts.driver.mode opts.debug_info

let write_out out text =
  match out with
  | Some path -> Sys_util.write_file path text
  | None -> print_string text

let single_input opts =
  match opts.driver.inputs with
  | [ f ] -> Some f
  | _ -> None

let usage_error () =
  prerr_endline usage;
  2

let command_error message =
  prerr_endline ("occ: error: " ^ message);
  2

let command_status = function
  | Ok _ -> 0
  | Error message -> command_error message

let with_input opts use =
  match single_input opts with
  | Some file -> command_status (use file)
  | None -> usage_error ()

let with_output_error write =
  try write (); Ok () with Sys_error message -> Error message

let cmi_prefix opts source =
  match opts.cmi_prefix with
  | Some _ as prefix -> prefix
  | None when opts.emit_cmi -> Some (Filename.remove_extension source)
  | None -> None

let compile_request opts ~filename ~modname =
  { (Pipeline.Request.create ~filename ~modname) with
    include_dirs = opts.driver.include_dirs; open_modules = opts.open_modules;
    nopervasives = opts.driver.nopervasives; nostdlib = opts.driver.nostdlib;
    no_alias_deps = opts.no_alias_deps; nolabels = opts.nolabels }

let prepare_impl opts = Ppx.prepare_implementation ~specs:opts.driver.ppx ~dump_source:opts.driver.dump_source
let prepare_intf opts = Ppx.prepare_interface ~specs:opts.driver.ppx ~dump_source:opts.driver.dump_source

let verify_source opts ~bits (request : Pipeline.Request.t) ast =
  let filename = request.filename in
  let interface = Filename.remove_extension filename ^ ".mli" in
  if opts.driver.verification = Off || not (Sys.file_exists interface) then Ok ()
  else
    let solver () =
      let cache = if opts.driver.no_cache then None
        else Result.to_option (Target.cache_dir ?override:opts.driver.cache_dir ()) in
      Proof_solver.for_compiler ~cache
    in
    let config = Proof_diagnostics.create ~mode:opts.driver.verification ~bits ~solver () in
    let step kind path = { Dep_graph.Step.modname = request.modname; kind; path } in
    Proof_diagnostics.verify_units (Some config) ~source_path:Fun.id
      ~implementation:(fun _ -> Ok ast) ~request:(fun _ -> request)
      [step `Mli interface; step `Ml filename]

let compile opts =
  let target = Target.resolve (Option.value opts.driver.target ~default:"host") in
  with_input opts (fun file ->
    let* target = target in
    let output_prefix = cmi_prefix opts file in
    let modname = Pipeline.module_name_of_file
      (Option.fold ~none:file ~some:(fun prefix -> prefix ^ ".ml") output_prefix) in
    let stdlib_dir = opts.driver.prebuilt_stdlib_dir in
    let include_dirs =
      match stdlib_dir with
      | Some dir when not (List.mem dir opts.driver.include_dirs) -> opts.driver.include_dirs @ [dir]
      | _ -> opts.driver.include_dirs
    in
    let summaries =
      if opts.emit_opt && Option.is_none stdlib_dir then None
      else Some (Export_summary.Loader.create ?archive:(Option.bind stdlib_dir Export_summary.find_archive) ())
    in
    let request =
      { (compile_request opts ~filename:file ~modname) with
        include_dirs; output_prefix; stdlib_dir; summaries; emit_cmi = opts.emit_cmi;
        export_policy = (if opts.emit_opt then Seal else Omit);
        target; mode = opts.driver.mode; debug_info = resolve_debug_info opts;
        emit_entry = not opts.is_mod }
    in
    let* ast = prepare_impl opts file in
    let* () = verify_source opts ~bits:63 request ast in
    let output : Pipeline.Destination.t = match opts.driver.output with
      | Some path -> File path
      | None -> Stdout
    in
    let before_emit exports =
      if opts.emit_opt then
        let prefix = Option.value ~default:(Filename.remove_extension file) output_prefix in
        Export_summary.write_unit ~prefix exports
    in
    let+ _ = Pipeline.compile_file_to ?ast ~before_emit ~output request in ())

let compile_embedded opts =
  let run () =
    let* filename = Option.to_result ~none:"compile-embedded expects one .ml input" (single_input opts) in
    if Option.is_some opts.driver.output && opts.driver.output = opts.driver.emit_header then
      Error "embedded C and header outputs must have different paths"
    else
      let modname = Pipeline.module_name_of_file filename in
      let output_prefix = cmi_prefix opts (Option.value ~default:filename opts.driver.output) in
      let request = { (compile_request opts ~filename ~modname) with
        emit_cmi = opts.emit_cmi; output_prefix } in
      let* ast = prepare_impl opts filename in
      let* () = verify_source opts ~bits:31 request ast in
      let+ { Embedded_c.source; header } = Pipeline.compile_embedded_file ?ast request in
      Option.iter (fun path -> Sys_util.write_if_changed path header) opts.driver.emit_header;
      match opts.driver.output with
      | Some path -> Sys_util.write_if_changed path source
      | None -> print_string source
  in
  command_status (Sys_util.io_result run)

let archive_opt opts =
  match opts.driver.inputs with
  | archive :: (_ :: _ as units) ->
      command_status (with_output_error (fun () -> Export_summary.write_archive ~archive ~units))
  | _ -> usage_error ()

let object_opt opts =
  match opts.driver.inputs with
  | [unit] when Filename.check_suffix unit ".opt" ->
      command_status (with_output_error (fun () -> Export_summary.write_unit_object unit))
  | _ -> usage_error ()

let compile_mli opts =
  with_input opts (fun file ->
    let prefix = match opts.cmi_prefix with
      | Some prefix -> prefix
      | None -> Filename.remove_extension (Option.value ~default:file opts.driver.output)
    in
    let modname = Pipeline.module_name_of_file (prefix ^ ".mli") in
    let request = { (compile_request opts ~filename:file ~modname) with output_prefix = Some prefix } in
    let* ast = prepare_intf opts file in
    let* () = Proof_diagnostics.check_interface opts.driver.verification file in
    Pipeline.compile_interface_file ?ast request)

let dump_lambda opts =
  with_input opts (fun file ->
    let modname = Pipeline.module_name_of_file file in
    let* ast = prepare_impl opts file in
    let* source =
      try Ok (if Option.is_some ast then "" else Sys_util.read_file file)
      with Sys_error msg -> Error msg
    in
    let+ program =
      Frontend.compile_implementation ?ast ~include_dirs:opts.driver.include_dirs
        ~nopervasives:opts.driver.nopervasives ~nostdlib:opts.driver.nostdlib
        ~open_modules:opts.open_modules ~filename:file ~modname source
      |> Result.map_error (fun {Frontend.msg} -> msg)
    in
    Printlambda.lambda Format.std_formatter program.Lambda.code;
    Format.pp_print_newline Format.std_formatter ())

let bindgen opts =
  with_input opts (fun file ->
    let modname = Pipeline.module_name_of_file file in
    let header_include = Option.map Filename.basename opts.driver.output in
    let* ast = prepare_intf opts file in
    let* { Bindgen_interface.Output.header; shim_c; _ } =
      if opts.embedded then
        Embedded_bindgen.generate_file ?ast ~include_dirs:opts.driver.include_dirs
          ?header_include ?generated_header:opts.generated_header ~filename:file ~modname ()
      else
        C_bindgen.generate_file ?ast ~include_dirs:opts.driver.include_dirs
          ~nopervasives:opts.driver.nopervasives ~nostdlib:opts.driver.nostdlib
          ?header_include ~filename:file ~modname ()
    in
    write_out opts.driver.output header;
    let shim_path = match opts.shim_out with
      | Some _ as path -> path
      | None -> Option.map (fun header -> Filename.remove_extension header ^ "_shim.c") opts.driver.output
    in
    Option.iter (fun path -> write_out (Some path) shim_c) shim_path;
    Ok ())

let build opts =
  if opts.driver.inputs = [] then usage_error ()
  else command_status (Driver.build { opts.driver with debug_info = resolve_debug_info opts })

let dispatch command opts =
  match command with
  | "build" -> build opts
  | "compile" -> compile opts
  | "compile-embedded" -> compile_embedded opts
  | "archive-opt" -> archive_opt opts
  | "object-opt" -> object_opt opts
  | "compile-mli" -> compile_mli opts
  | "bindgen" -> bindgen opts
  | "dump-lambda" -> dump_lambda opts
  | _ -> usage_error ()

let () =
  let code = match Array.to_list Sys.argv with
    | _ :: command :: args ->
        (match parse_opts args with
         | Ok opts -> dispatch command opts
         | Error msg -> prerr_endline ("occ: " ^ msg); 2)
    | _ -> usage_error ()
  in
  Compile_profile.mark "<occ>" "finished";
  exit code
