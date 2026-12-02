(* Shared front end for the QBE and embedded C backends. *)

let module_name_of_file filename =
  String.capitalize_ascii (Filename.remove_extension (Filename.basename filename))

module Request = struct
  type export_policy = Omit | Collect | Seal

  type t = {
    filename : string;
    modname : string;
    include_dirs : string list;
    hidden_include_dirs : string list;
    stdlib_dir : string option;
    output_prefix : string option;
    emit_cmi : bool;
    nopervasives : bool;
    nostdlib : bool;
    no_alias_deps : bool;
    nolabels : bool;
    open_modules : string list;
    emit_entry : bool;
    inline_single_thread_rc : bool;
    target : Target.t;
    mode : Build_mode.t;
    debug_info : bool;
    imports : (string * Anf.exports) list;
    summaries : Export_summary.Loader.t option;
    export_policy : export_policy;
  }

  let create ~filename ~modname =
    { filename; modname; include_dirs = []; hidden_include_dirs = []; stdlib_dir = None;
      output_prefix = None; emit_cmi = false; nopervasives = false;
      nostdlib = false; no_alias_deps = false; nolabels = false;
      open_modules = []; emit_entry = true; inline_single_thread_rc = false;
      target = Target.detect_host_target (); mode = Build_mode.Release; debug_info = false;
      imports = []; summaries = None; export_policy = Omit }
end

module Output = struct
  type t = {
    ssa : string;
    interface : string option;
    exports : Anf.exports;
  }
end

let lower_source ?ast ?input ?resolve_imports (request : Request.t) source =
  let open Sys_util.Result_syntax in
  let { Request.filename; modname; include_dirs; hidden_include_dirs; stdlib_dir; output_prefix;
        emit_cmi; nopervasives; nostdlib; no_alias_deps; nolabels; open_modules;
        mode; debug_info; imports; summaries; export_policy; _ } =
    request
  in
  let resolve_imports = Option.value ~default:(Option.is_some summaries) resolve_imports in
  let optimize = Build_mode.optimize mode in
  let* implementation =
    Frontend.compile_unit ?ast ~include_dirs ~hidden_include_dirs ?output_prefix ~emit_cmi ~nopervasives
      ~nostdlib ~no_alias_deps ~nolabels ~open_modules
      ~resolve_imports ?source_file:input ~filename ~modname source
    |> Result.map_error (fun { Frontend.msg } -> msg)
  in
  let { Frontend.Implementation.lambda; cmis; nonsuspending_externals; _ } = implementation in
  let load_exports = Option.map (fun loader unit_name ->
      let open Sys_util.Option_syntax in
      let* cmi = List.assoc_opt unit_name cmis in
      Export_summary.Loader.lookup loader ~unit_name ~cmi) summaries
  in
  let* anf, exported =
    Anf.lower ~use_builtins:(not nostdlib) ~include_dirs ?stdlib_dir ~imports
      ?load_exports ~nonsuspending_externals ~optimize ~debug_info
      ~source_file:filename ~collect_exports:(export_policy <> Omit) lambda
    |> Result.map_error (Printf.sprintf "unsupported: %s")
  in
  Ok (implementation, anf, exported)

let compile_source_with_input ?ast ?input (request : Request.t) source =
  let open Sys_util.Result_syntax in
  let { Request.filename; modname; emit_entry; inline_single_thread_rc; target;
        mode; debug_info; export_policy; _ } = request in
  let optimize = Build_mode.optimize mode in
  let* implementation, anf, exported = lower_source ?ast ?input request source in
  let { Frontend.Implementation.lambda; interface; _ } = implementation in
  let inline_leaf =
    match exported with
    | _ :: _ when optimize -> Lambda_opt.inline_export_leaves lambda.code anf.code
    | _ -> (fun _ -> None)
  in
  let anf, effects, borrowed = Arc_pass.run_with_effects ~exported anf in
  let unicode_validation =
    if modname = "Stdlib__Uchar" && exported <> [] then
      Lambda_opt.unicode_validations lambda.code
    else fun _ -> None
  in
  let il, exports =
    Codegen.compile_with_exports ~target ~emit_entry ~inline_single_thread_rc
      ~optimize ~debug_info ~unicode_validation ~exported ~effects
      ~inline_leaf ~borrowed anf
  in
  let dbgfile = if debug_info then Some filename else None in
  let ssa, exports =
    match export_policy with
    | Seal -> Export_summary.seal ?dbgfile il exports
    | Collect | Omit -> Qbe_il.to_string ?dbgfile il, exports
  in
  Ok { Output.ssa; interface; exports }

let compile_source ?ast request source = compile_source_with_input ?ast request source

let read_source filename =
  try Ok (Sys_util.read_file filename) with Sys_error msg -> Error msg

let compile_file ?ast ?input (request : Request.t) =
  let open Sys_util.Result_syntax in
  let* source = if Option.is_some ast then Ok ""
    else read_source (Option.value ~default:request.filename input) in
  compile_source_with_input ?ast ?input request source

let compile_embedded_file ?ast (request : Request.t) =
  let open Sys_util.Result_syntax in
  let request = { request with nostdlib = true; nopervasives = true;
    export_policy = Collect } in
  let* source = if Option.is_some ast then Ok "" else read_source request.filename in
  let* implementation, anf, exported = lower_source ?ast ~resolve_imports:true request source in
  let anf, _, _ = Arc_pass.run_with_effects ~exported anf in
  Embedded_c.emit ~cmis:implementation.cmis ~modname:request.modname ~exported anf

let compile_interface_file ?ast ?input (request : Request.t) =
  let open Sys_util.Result_syntax in
  let { Request.filename; modname; include_dirs; hidden_include_dirs; output_prefix; nopervasives;
        nostdlib; no_alias_deps; nolabels; open_modules; _ } = request
  in
  let* source = if Option.is_some ast then Ok ""
    else read_source (Option.value ~default:filename input) in
  Frontend.compile_interface ?ast ~include_dirs ~hidden_include_dirs ?output_prefix ~nopervasives
    ~nostdlib ~no_alias_deps ~nolabels ~open_modules ~filename ~modname source
  |> Result.map_error (fun { Frontend.msg } -> msg)
