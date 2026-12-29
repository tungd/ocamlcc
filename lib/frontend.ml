(* Frontend: OCaml source -> typed, pattern-match-compiled Lambda IR.

   Links against the official compiler-libs: Parse (syntax), Typemod
   (typechecking), Translmod (Lambda lowering). Frontend fidelity is free —
   modules, functors, GADTs and polymorphic variants all reach us already
   desugared; rejecting constructs happens downstream in [Codegen]. *)

type error = { msg : string }

let rec split_function_type env ty =
  let ty = Ctype.expand_head env ty in
  match Types.get_desc ty with
  | Types.Tpoly (inner, _) -> split_function_type env inner
  | Types.Tarrow (_, arg, ret, _) ->
      let params, result = split_function_type env ret in
      arg :: params, result
  | _ -> [], ty

let matches_cmi ~symbol path =
  let unit_name = String.sub symbol 0 (String.index symbol '.') in
  match Load_path.find_normalized (unit_name ^ ".cmi") with
  | actual -> Sys_util.realpath_or_self actual = Sys_util.realpath_or_self path
  | exception Not_found -> false

let iter_signature_slots visit signature =
  let rec iter slot = function
    | [] -> ()
    | item :: rest when Includemod.is_runtime_component item ->
        visit item (Some slot);
        iter (slot + 1) rest
    | item :: rest ->
        visit item None;
        iter slot rest
  in
  iter 0 signature

let error_msg exn =
  let format_report err =
    let buf = Buffer.create 256 in
    let ppf = Format.formatter_of_buffer buf in
    Format.fprintf ppf "%a@." Location.print_report err;
    Format.pp_print_flush ppf ();
    String.trim (Buffer.contents buf)
  in
  let fallback () =
    let lid l = String.concat "." (Longident.flatten l) in
    match exn with
    | Env.Error (Env.Lookup_error (_, _, lookup)) -> (
        match lookup with
        | Env.Unbound_value (l, _) -> "Unbound value " ^ lid l
        | Env.Unbound_type l -> "Unbound type " ^ lid l
        | Env.Unbound_constructor l -> "Unbound constructor " ^ lid l
        | Env.Unbound_label l -> "Unbound label " ^ lid l
        | Env.Unbound_module l -> "Unbound module " ^ lid l
        | Env.Unbound_class l -> "Unbound class " ^ lid l
        | Env.Unbound_modtype l -> "Unbound module type " ^ lid l
        | Env.Unbound_cltype l -> "Unbound class type " ^ lid l
        | _ -> "Environment lookup error (details unavailable)")
    | _ -> Printexc.to_string exn
  in
  let render err = try format_report err with _ -> fallback () in
  match (try Location.error_of_exn exn with _ -> None) with
  | Some (`Ok err) -> render err
  | Some `Already_displayed | None -> (
      match exn with
      | Location.Error err -> render err
      | _ -> fallback ())

let with_flags ~include_dirs ~emit_cmi ~nopervasives ~nostdlib ?interface_cmi
    ?(hidden_include_dirs = []) ?(no_alias_deps = false) ?(nolabels = false)
    ?(open_modules = []) f =
  let flags = Misc.[
    R (Clflags.include_dirs, include_dirs);
    R (Clflags.hidden_include_dirs, hidden_include_dirs);
    R (Clflags.dont_write_files, not emit_cmi);
    R (Clflags.cmi_file, interface_cmi);
    R (Clflags.nopervasives, nopervasives);
    R (Clflags.no_std_include, nostdlib);
    R (Clflags.no_alias_deps, no_alias_deps);
    R (Clflags.classic, nolabels);
    (* Later -open flags shadow earlier ones. *)
    R (Clflags.open_modules, List.rev open_modules);
  ] in
  let warnings = Warnings.backup () in
  let restore () =
    Warnings.restore warnings;
    Typecore.reset_delayed_checks ();
    Btype.cleanup_abbrev ();
    Translmod.reset ();
    (* init_path also clears Env's persistent interface cache. *)
    Compmisc.init_path ()
  in
  Fun.protect ~finally:restore (fun () ->
    Misc.protect_refs flags (fun () ->
      ignore (Warnings.parse_options false "-a+8+11+12");
      Compmisc.init_path ();
      f ()))

module Implementation = struct
  type t = {
    lambda : Lambda.program;
    cmis : (string * string) list;
    interface : string option;
    nonsuspending_externals : string list;
  }
end

(* The attribute describes the native symbol's ABI. Read it from typed
   declarations and imported references before Lambda drops attributes. *)
let nonsuspending_externals structure =
  let symbols = ref [] in
  let record (description : Types.value_description) =
    let nosuspend attribute =
      attribute.Parsetree.attr_name.txt = "ocamlcc.nosuspend"
    in
    match description.val_kind with
    | Val_prim primitive when List.exists nosuspend description.val_attributes ->
        symbols := Primitive.native_name primitive :: !symbols
    | _ -> ()
  in
  let default = Tast_iterator.default_iterator in
  let expr iterator (expression : Typedtree.expression) =
    (match expression.exp_desc with
     | Texp_ident (_, _, description) -> record description
     | _ -> ());
    default.expr iterator expression
  in
  let value_description iterator (declaration : Typedtree.value_description) =
    record declaration.val_val;
    default.value_description iterator declaration
  in
  let iterator = { default with expr; value_description } in
  iterator.structure iterator structure;
  List.sort_uniq String.compare !symbols

let parse_source parse ~filename ~source = function
  | Some ast -> ast
  | None ->
      let lexbuf = Lexing.from_string source in
      Lexing.set_filename lexbuf filename;
      parse lexbuf

let parse_file parse ~filename path =
  parse_source parse ~filename ~source:(Sys_util.read_file path) None

let with_parsed_env parse ~filename ~source ast f () =
  Location.input_name := filename;
  let parsetree = parse_source parse ~filename ~source ast in
  f parsetree (Compmisc.initial_env ())

let with_interface_env ?(include_dirs = []) ?hidden_include_dirs ?(nostdlib = false)
    ?(no_alias_deps = false) ?(open_modules = []) ~filename source f =
  try
    with_flags ~include_dirs ?hidden_include_dirs ~emit_cmi:false
      ~nopervasives:false ~nostdlib ~no_alias_deps ~open_modules
      (with_parsed_env Parse.interface ~filename ~source None (fun parsetree env ->
        Ok (f env parsetree)))
  with exn -> Error { msg = error_msg exn }

let with_implementation ?ast ?(include_dirs = []) ?hidden_include_dirs ?output_prefix ?interface_cmi ?(emit_cmi = false)
    ?(nopervasives = false) ?(nostdlib = false) ?(no_alias_deps = false)
    ?(nolabels = false) ?(open_modules = [])
    ?source_file ~filename ~modname source visit =
  let source_file = Option.value ~default:filename source_file in
  try
    with_flags ~include_dirs ?hidden_include_dirs ?interface_cmi ~emit_cmi ~nopervasives ~nostdlib ~no_alias_deps
      ~nolabels ~open_modules
      (with_parsed_env Parse.implementation ~filename ~source ast (fun parsetree env ->
        Compile_profile.mark modname "parsed";
        let prefix =
          Option.value ~default:(Filename.remove_extension filename)
            output_prefix
        in
        let unit_info = Unit_info.make ~source_file Impl prefix in
        let impl = Typemod.type_implementation unit_info env parsetree in
        Compile_profile.mark modname "typed";
        Ok (visit unit_info impl)))
  with exn -> Error { msg = error_msg exn }

let compile_unit ?ast ?include_dirs ?hidden_include_dirs ?output_prefix ?interface_cmi ?(emit_cmi = false)
    ?nopervasives ?nostdlib ?no_alias_deps ?nolabels ?open_modules ~resolve_imports
    ?source_file ~filename ~modname source =
  let source_file = Option.value ~default:filename source_file in
  with_implementation ?ast ?include_dirs ?hidden_include_dirs ?output_prefix ?interface_cmi ~emit_cmi
    ?nopervasives ?nostdlib ?no_alias_deps ?nolabels ?open_modules ~source_file
    ~filename ~modname source (fun unit_info impl ->
        let program, nonsuspending_externals =
          let program =
            Translmod.transl_implementation modname
              (impl.Typedtree.structure, impl.Typedtree.coercion)
          in
          let program = { program with Lambda.code = Tmc.rewrite program.Lambda.code } in
          program, nonsuspending_externals impl.structure
        in
        Compile_profile.mark modname "lambda";
        let find_cmi name =
          match Load_path.find_normalized (name ^ ".cmi") with
          | path -> Some path
          | exception Not_found -> None
        in
        let interface = match interface_cmi with
          | Some _ as path -> path
          | None when Sys.file_exists (Unit_info.mli_from_source unit_info) -> find_cmi modname
          | None when emit_cmi ->
              let path = Unit_info.Artifact.filename (Unit_info.cmi unit_info) in
              if Sys.file_exists path then Some path else None
          | None -> None
        in
        let cmis =
          if resolve_imports then
            Env.imports ()
            |> List.filter_map (fun (name, _) ->
                   Option.map (fun path -> name, path) (find_cmi name))
          else []
        in
        { Implementation.lambda = program; cmis; interface; nonsuspending_externals })

let compile_implementation ?ast ?include_dirs ?hidden_include_dirs ?output_prefix ?emit_cmi ?nopervasives
    ?nostdlib ?no_alias_deps ?nolabels ?open_modules ~filename ~modname source =
  compile_unit ?ast ?include_dirs ?hidden_include_dirs ?output_prefix ?emit_cmi ?nopervasives ?nostdlib
    ?no_alias_deps ?nolabels ?open_modules ~resolve_imports:false
    ~filename ~modname source
  |> Result.map (fun (unit : Implementation.t) -> unit.lambda)

let compile_interface ?(visit = ignore) ?ast ?(include_dirs = []) ?hidden_include_dirs ?output_prefix
    ?(nopervasives = false) ?(nostdlib = false) ?(no_alias_deps = false)
    ?(nolabels = false) ?(open_modules = []) ~filename ~modname source :
    (string, error) result =
  ignore modname;
  try
    with_flags ~include_dirs ?hidden_include_dirs ~emit_cmi:true ~nopervasives ~nostdlib
      ~no_alias_deps ~nolabels ~open_modules
      (with_parsed_env Parse.interface ~filename ~source ast (fun parsetree env ->
        let prefix =
          Option.value ~default:(Filename.remove_extension filename)
            output_prefix
        in
        let unit_info = Unit_info.make ~source_file:filename Intf prefix in
        let sg = Typemod.type_interface env parsetree in
        let cmi_art = Unit_info.cmi unit_info in
        let cmi =
          Env.save_signature ~alerts:Misc.Stdlib.String.Map.empty
            sg.Typedtree.sig_type cmi_art
        in
        Typemod.save_signature unit_info sg env cmi;
        visit sg;
        Ok (Unit_info.Artifact.filename cmi_art)))
  with exn -> Error { msg = error_msg exn }

let with_typed_interface ?ast ?(include_dirs = []) ?(nopervasives = false)
    ?(nostdlib = false) ~filename source f : ('a, error) result =
  try
    with_flags ~include_dirs ~emit_cmi:false ~nopervasives ~nostdlib
      (with_parsed_env Parse.interface ~filename ~source ast (fun parsetree env ->
        let sg = Typemod.type_interface env parsetree in
        Ok (f sg sg.Typedtree.sig_final_env)))
  with exn -> Error { msg = error_msg exn }
