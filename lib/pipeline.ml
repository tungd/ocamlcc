(* Shared front end for the QBE and embedded C backends. *)

let module_name_of_file filename =
  String.capitalize_ascii (Filename.remove_extension (Filename.basename filename))

include Pipeline_types

type _ sink =
  | Memory : string sink
  | Stream : Destination.t * (Anf.exports -> unit) -> unit sink

let render : type ssa. ssa sink -> ?dbgfile:string -> Request.export_policy ->
    Qbe_il.module_ -> Anf.exports -> ssa * Anf.exports =
  fun sink ?dbgfile policy il exports ->
    let il, name, exports = match policy with
      | Request.Seal -> Export_summary.seal ?dbgfile il exports
      | Collect | Omit -> il, Fun.id, exports
    in
    let emit write il = Qbe_il.emit_module ?dbgfile ~name write il in
    match sink with
    | Memory ->
        let buffer = Buffer.create 4096 in
        emit (Buffer.add_string buffer) il;
        Buffer.contents buffer, exports
    | Stream (destination, before_emit) ->
        before_emit exports;
        (match destination with
        | Stdout -> emit (output_string stdout) il
        | File path ->
            let channel = open_out_bin path in
            try
              emit (output_string channel) il;
              close_out channel
            with exn ->
              close_out_noerr channel;
              raise exn);
        (), exports

let validate_arc ~borrowed_params (request : Request.t) anf =
  if Sys.getenv_opt "OCC_VALIDATE_ARC" <> Some "1" then Ok ()
  else match Arc_check.check ~borrowed_params anf with
    | [] -> Ok ()
    | violations ->
        let lines = List.map Arc_check.Violation.to_string violations in
        Error (String.concat "\n  " ((request.filename ^ ": invalid ARC output") :: lines))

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
    Frontend.compile_unit ?ast ~include_dirs ~hidden_include_dirs ?output_prefix
      ?interface_cmi:request.interface_cmi ~emit_cmi ~nopervasives
      ~nostdlib ~no_alias_deps ~nolabels ~open_modules
      ~resolve_imports ?source_file:input ~filename ~modname source
    |> Result.map_error (fun { Frontend.msg } -> msg)
  in
  Compile_profile.mark modname "frontend";
  let { Frontend.Implementation.lambda; cmis; nonsuspending_externals; _ } = implementation in
  let cache = Hashtbl.create 16 in
  let load_exports unit_name =
    Sys_util.memoized cache unit_name (fun () ->
      match imports unit_name with
      | Some _ as exports -> exports
      | None ->
          let open Sys_util.Option_syntax in
          let* loader = summaries in
          let* cmi = List.assoc_opt unit_name cmis in
          Export_summary.Loader.lookup loader ~unit_name ~cmi)
  in
  let* anf, exported =
    Anf.lower ~use_builtins:(not nostdlib) ~include_dirs ?stdlib_dir
      ~load_exports ~nonsuspending_externals ~optimize ~debug_info
      ~source_file:filename ~int_bits ~collect_exports:(export_policy <> Omit) lambda
    |> Result.map_error (Printf.sprintf "unsupported: %s")
  in
  Compile_profile.mark modname "anf";
  Ok (implementation, anf, exported)

let compile_source_with_input ?ast ?input sink (request : Request.t) source =
  let open Sys_util.Result_syntax in
  let { Request.filename; modname; emit_entry; target;
        mode; debug_info; export_policy; _ } = request in
  let optimize = Build_mode.optimize mode in
  let* interface, anf, exported, inline_leaf, unicode_validation =
    let+ { Frontend.Implementation.lambda; interface; _ }, anf, exported =
      lower_source ?ast ?input request source
    in
    let anf = if optimize then Anf_sccp.run anf else anf in
    let inline_leaf =
      match exported with
      | _ :: _ when optimize -> Lambda_opt.inline_export_leaves lambda.code anf.code
      | _ -> (fun _ -> None)
    in
    let unicode_validations =
      if modname = "Stdlib__Uchar" && exported <> [] then
        let validation = Lambda_opt.unicode_validations lambda.code in
        List.fold_left (fun results (_, id) ->
          match validation id with
          | Some fact -> Ident.Map.add id fact results
          | None -> results) Ident.Map.empty exported
      else Ident.Map.empty
    in
    interface, anf, exported, inline_leaf, (fun id -> Ident.Map.find_opt id unicode_validations)
  in
  let anf = Module_pins.run anf in
  let anf, effects, borrowed, borrowed_params = Arc_pass.run_with_effects ~exported anf in
  let* () = validate_arc ~borrowed_params request anf in
  Compile_profile.mark modname "arc";
  let il, exports =
    Codegen.compile_with_exports ~target ~emit_entry
      ~optimize ~debug_info ~unicode_validation ~exported ~effects
      ~inline_leaf ~borrowed anf
  in
  Compile_profile.mark modname "codegen";
  let dbgfile = if debug_info then Some filename else None in
  let ssa, exports = render sink ?dbgfile export_policy il exports in
  Compile_profile.mark modname "ssa";
  Ok { Output.ssa; interface; exports }

let compile_source ?ast request source = compile_source_with_input ?ast Memory request source

let read_source ~ast ?input filename =
  if Option.is_some ast then Ok ""
  else
    try Ok (Sys_util.read_file (Option.value ~default:filename input))
    with Sys_error msg -> Error msg

let compile_file_with ?ast ?input sink (request : Request.t) =
  let open Sys_util.Result_syntax in
  let* source = read_source ~ast ?input request.filename in
  compile_source_with_input ?ast ?input sink request source

let compile_file ?ast ?input request = compile_file_with ?ast ?input Memory request

let compile_file_to ?ast ?input ?(before_emit = ignore) ~output request =
  Sys_util.io_result (fun () -> compile_file_with ?ast ?input (Stream (output, before_emit)) request)

let compile_embedded_file ?ast (request : Request.t) =
  let open Sys_util.Result_syntax in
  let request = { request with nostdlib = true; nopervasives = true;
    export_policy = Collect } in
  let* source = read_source ~ast request.filename in
  let* { Frontend.Implementation.cmis; _ }, anf, exported =
    lower_source ?ast ~resolve_imports:true ~int_bits:31 request source
  in
  let anf = if Build_mode.optimize request.mode then Anf_sccp.run ~int_bits:31 anf else anf in
  let anf, _, _, borrowed_params = Arc_pass.run_with_effects ~exported ~borrow_paths:false anf in
  let* () = validate_arc ~borrowed_params request anf in
  Embedded_c.emit ~cmis ~modname:request.modname ~exported anf

let compile_interface_file ?ast ?input (request : Request.t) =
  let open Sys_util.Result_syntax in
  let { Request.filename; modname; include_dirs; hidden_include_dirs; output_prefix; nopervasives;
        nostdlib; no_alias_deps; nolabels; open_modules; _ } = request
  in
  let* source = read_source ~ast ?input filename in
  Frontend.compile_interface ?ast ~include_dirs ~hidden_include_dirs ?output_prefix ~nopervasives
    ~nostdlib ~no_alias_deps ~nolabels ~open_modules ~filename ~modname source
  |> Result.map_error (fun { Frontend.msg } -> msg)

let compile_prepared_with ~parsed ~kind ?input sink (request : Request.t) =
  let open Sys_util.Result_syntax in
  let path = Option.value ~default:request.filename input in
  match kind with
  | `Mli ->
      let* ast = Ppx.Prepared.interface parsed path in
      let+ _ = compile_interface_file ?ast ?input request in
      None
  | `Ml ->
      let* ast = Ppx.Prepared.implementation parsed path in
      let+ output = compile_file_with ?ast ?input sink request in
      Some output

let compile_prepared ~parsed ~kind ?input request =
  compile_prepared_with ~parsed ~kind ?input Memory request

let compile_prepared_to ~parsed ~kind ?input ~output request =
  Sys_util.io_result (fun () -> compile_prepared_with ~parsed ~kind ?input (Stream (output, ignore)) request)

let copy_interface ~prefix (output : _ Output.artifact) =
  let destination = prefix ^ ".cmi" in
  Option.iter (fun source ->
    if source <> destination then Sys_util.write_if_changed destination (Sys_util.read_file source))
    output.interface
