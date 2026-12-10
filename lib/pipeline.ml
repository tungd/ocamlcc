(* Shared front end for the QBE and embedded C backends. *)

let module_name_of_file filename =
  String.capitalize_ascii (Filename.remove_extension (Filename.basename filename))

include Pipeline_types

let lower_source ?ast ?input ?resolve_imports ?(int_bits = 63) (request : Request.t) source =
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
      ~source_file:filename ~int_bits ~collect_exports:(export_policy <> Omit) lambda
    |> Result.map_error (Printf.sprintf "unsupported: %s")
  in
  Compile_profile.mark modname "anf";
  Ok (implementation, anf, exported)

let compile_source_with_input ?ast ?input (request : Request.t) source =
  let open Sys_util.Result_syntax in
  let { Request.filename; modname; emit_entry; inline_single_thread_rc; target;
        mode; debug_info; export_policy; _ } = request in
  let optimize = Build_mode.optimize mode in
  let* implementation, anf, exported = lower_source ?ast ?input request source in
  let anf = if optimize then Anf_sccp.run anf else anf in
  let { Frontend.Implementation.lambda; interface; _ } = implementation in
  let inline_leaf =
    match exported with
    | _ :: _ when optimize -> Lambda_opt.inline_export_leaves lambda.code anf.code
    | _ -> (fun _ -> None)
  in
  let anf, effects, borrowed = Arc_pass.run_with_effects ~exported anf in
  Compile_profile.mark modname "arc";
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
  Compile_profile.mark modname "codegen";
  let dbgfile = if debug_info then Some filename else None in
  let ssa, exports =
    match export_policy with
    | Seal -> Export_summary.seal ?dbgfile il exports
    | Collect | Omit -> Qbe_il.to_string ?dbgfile il, exports
  in
  Compile_profile.mark modname "ssa";
  Ok { Output.ssa; interface; exports }

let compile_source ?ast request source = compile_source_with_input ?ast request source

let read_source ~ast ?input filename =
  if Option.is_some ast then Ok ""
  else
    try Ok (Sys_util.read_file (Option.value ~default:filename input))
    with Sys_error msg -> Error msg

let compile_file ?ast ?input (request : Request.t) =
  let open Sys_util.Result_syntax in
  let* source = read_source ~ast ?input request.filename in
  compile_source_with_input ?ast ?input request source

let compile_embedded_file ?ast (request : Request.t) =
  let open Sys_util.Result_syntax in
  let request = { request with nostdlib = true; nopervasives = true;
    export_policy = Collect } in
  let* source = read_source ~ast request.filename in
  let* implementation, anf, exported = lower_source ?ast ~resolve_imports:true ~int_bits:31 request source in
  let anf = if Build_mode.optimize request.mode then Anf_sccp.run ~int_bits:31 anf else anf in
  let anf, _, _ = Arc_pass.run_with_effects ~exported anf in
  Embedded_c.emit ~cmis:implementation.cmis ~modname:request.modname ~exported anf

let compile_interface_file ?ast ?input (request : Request.t) =
  let open Sys_util.Result_syntax in
  let { Request.filename; modname; include_dirs; hidden_include_dirs; output_prefix; nopervasives;
        nostdlib; no_alias_deps; nolabels; open_modules; _ } = request
  in
  let* source = read_source ~ast ?input filename in
  Frontend.compile_interface ?ast ~include_dirs ~hidden_include_dirs ?output_prefix ~nopervasives
    ~nostdlib ~no_alias_deps ~nolabels ~open_modules ~filename ~modname source
  |> Result.map_error (fun { Frontend.msg } -> msg)

let compile_prepared ~parsed ~kind ?input (request : Request.t) =
  let open Sys_util.Result_syntax in
  let path = Option.value ~default:request.filename input in
  match kind with
  | `Mli ->
      let+ _ = compile_interface_file ?ast:(Ppx.Prepared.interface parsed path) ?input request in
      None
  | `Ml ->
      let+ output = compile_file ?ast:(Ppx.Prepared.implementation parsed path) ?input request in
      Some output

let copy_interface ~prefix (output : Output.t) =
  let destination = prefix ^ ".cmi" in
  Option.iter (fun source ->
    if source <> destination then Sys_util.write_if_changed destination (Sys_util.read_file source))
    output.interface
