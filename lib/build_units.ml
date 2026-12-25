open Sys_util
open Result_syntax

include Build_units_types

module Names = Map.Make (String)

let read_refs ~hasher ~cmi_imports ~parsed available include_dirs step =
  let find name =
    match Names.find_opt name available with
    | Some path when Sys.file_exists path -> Some path
    | _ ->
        Interface_cache.find_in ~dirs:include_dirs
          ~filenames:[String.uncapitalize_ascii name ^ ".cmi"; name ^ ".cmi"]
  in
  let sidecars fields ~name ~prefix =
    let sidecar = prefix ^ ".exports" in
    let* fields =
      if Sys.file_exists sidecar then
        let* metadata = Interface_cache.fingerprint ~hasher (name ^ ".exports") sidecar in
        let label = name ^ ".exports#obj" in
        let* object_file =
          match String.split_on_char '\n' (read_file sidecar) with
          | _header :: obj_name :: _ when String.trim obj_name <> "" ->
              let path = Filename.concat (Filename.dirname sidecar) (String.trim obj_name) in
              if Sys.file_exists path then Interface_cache.fingerprint ~hasher label path
              else Ok (label, "missing")
          | _ -> Ok (label, "none")
        in
        Ok (object_file :: metadata :: fields)
      else Ok fields
    in
    Interface_cache.optional_file ~hasher fields ~name ~prefix ".exports_bin"
  in
  let imports ~name:_ path =
    match Hashtbl.find_opt cmi_imports path with
    | Some names -> names
    | None ->
        let names =
          match Cmi_format.read_cmi path with
          | info -> List.map fst info.cmi_crcs
          | exception _ -> []
        in
        Hashtbl.replace cmi_imports path names;
        names
  in
  Interface_cache.fingerprints ~hasher ~parsed ~resolve_name:Fun.id ~find ~sidecars ~imports step

let unit_cache_key ~hasher ~cmi_imports ~parsed ~toolchain_key ~include_dirs ~available ~has_mli
    ~publish_object (step : Dep_graph.Step.t) =
  let* source = Interface_cache.fingerprint ~hasher "source" step.path in
  let* imported = read_refs ~hasher ~cmi_imports ~parsed available include_dirs step in
  let role = match step.kind with `Mli -> "interface" | `Ml -> "implementation" in
  Ok
    (Build_cache.key
       ([ "toolchain", toolchain_key;
          "unit", step.modname;
          "role", role;
          "path", step.path;
          "has-mli", string_of_bool has_mli;
          "publish", string_of_bool publish_object;
          source ]
       @ Ppx.Prepared.cache_fields parsed step.path
       @ imported))

let copy_cached ~source ~destination base extensions =
  List.iter (fun ext ->
    let src = Filename.concat source (base ^ ext) in
    if Sys.file_exists src then
      write_if_changed (Filename.concat destination (base ^ ext)) (read_file src))
    extensions

let compile_entry_unit ~cache_dir ~hasher ~toolchain_key ~work_dir ~qbe ~(target : Target.t)
    ~verbose local_units =
  let build_into dir =
    let ssa = Filename.concat work_dir "ocamlcc_entry.ssa" in
    let asm = Filename.concat dir "ocamlcc_entry.s" in
    Out_channel.with_open_bin ssa (fun channel ->
      Qbe_il.emit_module (output_string channel) { funcs = [Codegen.entry_point local_units]; datas = [] });
    Linker.emit_assembly ~verbose ~trace_embedded:true ~qbe target ~ssa ~asm
  in
  match cache_dir with
  | None ->
      let+ () = build_into work_dir in
      (Filename.concat work_dir "ocamlcc_entry.s", false)
  | Some cache ->
      let store = Filename.concat cache "occ-unit" in
      let key =
        Build_cache.key
          ([ "toolchain", toolchain_key; "kind", "entry" ]
          @ List.map (fun name -> "module", name) local_units)
      in
      let+ entry = Build_cache.ensure ~hasher ~store ~key build_into in
      (Filename.concat entry.directory "ocamlcc_entry.s", entry.hit)

let compile ?verification (request : Request.t) =
  let { Request.steps; parsed; work_dir; include_dirs; stdlib; nostdlib; nopervasives;
        include_main; publish_object; mode; debug_info; hasher;
        cache_dir; toolchain_key; qbe; target; verbose } =
    request
  in
  let cmi_imports = Hashtbl.create 128 in
  let input_digests = Hashtbl.create 256 in
  let input_hasher : Build_cache.hasher =
    { file = (fun path ->
        match Hashtbl.find_opt input_digests path with
        | Some digest -> Ok digest
        | None ->
            let+ digest = hasher.file path in
            Hashtbl.replace input_digests path digest;
            digest);
      tree = hasher.tree }
  in
  let cmi_dir = Filename.concat work_dir "cmi" in
  mkdir_p cmi_dir;
  let implementations, interfaces =
    List.partition (fun (step : Dep_graph.Step.t) -> step.kind = `Ml) steps
  in
  let local_units =
    List.map (fun (step : Dep_graph.Step.t) -> step.modname) implementations
  in
  let stdlib_dir = Stdlib_build.interface_dir stdlib in
  let archive = Stdlib_build.archive stdlib in
  let summaries =
    Some (Export_summary.Loader.create ?archive ~exclude_units:local_units ())
  in
  let unit_store = Option.map (fun c -> Filename.concat c "occ-unit") cache_dir in
  let request (step : Dep_graph.Step.t) =
    let prefix = Filename.concat cmi_dir (String.uncapitalize_ascii step.modname) in
    let has_mli = step.kind = `Ml && List.exists (fun (intf : Dep_graph.Step.t) ->
      intf.modname = step.modname) interfaces in
    { (Pipeline.Request.create ~filename:step.path ~modname:step.modname) with
      include_dirs; output_prefix = Some prefix; nopervasives; nostdlib;
      interface_cmi = (if has_mli then Some (prefix ^ ".cmi") else None);
      emit_cmi = not has_mli;
      mode; debug_info; target; stdlib_dir; summaries; emit_entry = false;
      export_policy = (if publish_object then Seal else Collect) }
  in
  let rec compile_steps available prefixes assemblies object_interface compiled hits = function
    | [] ->
        let+ assemblies, entry_hit =
          if include_main && implementations <> [] then
            let+ entry_asm, hit =
              compile_entry_unit ~cache_dir ~hasher ~toolchain_key ~work_dir ~qbe ~target
                ~verbose local_units
            in
            List.rev (entry_asm :: assemblies), hit
          else Ok (List.rev assemblies, false)
        in
        let hits = hits + (if entry_hit then 1 else 0) in
        let compiled = compiled + (if include_main && implementations <> [] && not entry_hit then 1 else 0) in
        { assemblies; object_interface; compiled; hits }
    | (step : Dep_graph.Step.t) :: rest ->
        let base = String.uncapitalize_ascii step.modname in
        let work_prefix = Filename.concat cmi_dir base in
        let is_impl = step.kind = `Ml in
        let input = request step in
        let has_mli = Option.is_some input.interface_cmi in
        let imports name =
          match Names.find_opt name prefixes with
          | Some prefix -> Result.to_option (Export_summary.Intermediate.read ~prefix)
          | None when List.mem name local_units -> None
          | None -> Stdlib_build.imports stdlib name
        in
        let write ~cmi_target ~work_target =
          let prefix = Filename.concat cmi_target base in
          let req = { input with output_prefix = Some prefix; imports } in
          let ssa = Filename.concat work_dir (base ^ ".ssa") in
          let* output = Pipeline.compile_prepared_to ~parsed ~kind:step.kind ~output:(File ssa) req in
          match output with
          | None -> Ok None
          | Some output ->
              let asm = Filename.concat work_target (base ^ ".s") in
              let* () = Linker.emit_assembly ~verbose ~trace_embedded:true ~qbe target ~ssa ~asm in
              Compile_profile.mark step.modname "assembly";
              Pipeline.copy_interface ~prefix output;
              Export_summary.Intermediate.write ~prefix output.exports;
              Ok (if publish_object then Some output.exports else None)
        in
        let* exports, hit, asm =
          match unit_store with
          | None ->
              let+ exports = write ~cmi_target:cmi_dir ~work_target:work_dir in
              exports, false, Filename.concat work_dir (base ^ ".s")
          | Some store ->
              let* key =
                unit_cache_key ~hasher:input_hasher ~cmi_imports ~parsed ~toolchain_key
                  ~include_dirs ~available ~has_mli
                  ~publish_object:(is_impl && publish_object) step
              in
              let fresh_exports = ref None in
              let* entry = Build_cache.ensure ~hasher ~store ~key (fun dir ->
                let+ exports = write ~cmi_target:dir ~work_target:dir in
                fresh_exports := exports)
              in
              let copy = copy_cached ~source:entry.directory in
              copy ~destination:cmi_dir base (if is_impl then [".cmi"; ".exports_bin"] else [".cmi"]);
              let+ exports = match step.kind, !fresh_exports with
                | `Ml, None when publish_object ->
                    let+ value = Export_summary.Intermediate.read ~prefix:work_prefix in
                    Some value
                | _, value -> Ok value
              in
              exports, entry.hit, Filename.concat entry.directory (base ^ ".s")
        in
        let compiled, hits = if hit then compiled, hits + 1 else compiled + 1, hits in
        let cmi = work_prefix ^ ".cmi" in
        let available =
          if not is_impl || Sys.file_exists cmi then Names.add step.modname cmi available else available
        in
        if not hit then begin
          Gc.full_major ();
          Compile_profile.mark step.modname "collection"
        end;
        if not is_impl then compile_steps available prefixes assemblies object_interface compiled hits rest
        else
          let object_interface = match exports with
            | Some exports when Sys.file_exists cmi -> Some (step.modname, cmi, exports)
            | _ -> object_interface
          in
          compile_steps available (Names.add step.modname work_prefix prefixes) (asm :: assemblies)
            object_interface compiled hits rest
  in
  let* compiled = compile_steps Names.empty Names.empty [] None 0 0 steps in
  let+ () = Proof_diagnostics.verify_units verification ~source_path:Fun.id
      ~implementation:(Ppx.Prepared.implementation parsed) ~request steps in
  compiled
