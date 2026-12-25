open Sys_util
open Result_syntax

module Names = Map.Make (String)
module Name_set = Set.Make (String)

include Pkg_build_types.Compile

let rewriter_spec (rewriter : Rewriter.t) : Ppx.spec =
  { prog = rewriter.executable; args = "--as-ppx" :: rewriter.args }

type layout = {
  map_name : string -> string;
  public : string -> bool;
  open_modules : string list;
  closed_aliases : string list;
}

let ordinary_layout = {
  map_name = Fun.id; public = (fun _ -> true); open_modules = []; closed_aliases = [];
}

let generate_alias file mappings =
  let body =
    List.map (fun (source, target) -> Printf.sprintf "module %s = %s\n" source target) mappings
    |> String.concat "" in
  write_if_changed file body

let wrapped_sources ~directory ~wrap ~exports sources =
  let names =
    List.map Pipeline.module_name_of_file sources |> List.sort_uniq String.compare
  in
  let internal = List.filter (fun name -> name <> wrap) names in
  let alias = wrap ^ "__" in
  let private_name name = alias ^ name in
  let map_name name = if List.mem name internal then private_name name else name in
  let source_dir = Filename.concat directory "aliases" in
  mkdir_p source_dir;
  let alias_path name = Filename.concat source_dir (String.uncapitalize_ascii name ^ ".ml") in
  let internal_alias = alias_path alias in
  let mappings = List.map (fun name -> (name, private_name name)) internal in
  generate_alias internal_alias mappings;
  let public_alias =
    if List.mem wrap names then []
    else
      let path = alias_path wrap in
      let mappings = if exports = [] then mappings
        else List.filter (fun (name, _) -> List.mem name exports) mappings in
      generate_alias path mappings;
      [path]
  in
  let layout =
    { map_name; public = String.equal wrap; open_modules = [alias];
      closed_aliases = alias :: (if public_alias = [] then [] else [wrap]) } in
  (layout, [internal_alias], public_alias)

let copy_artifacts ~stage_objects source destination =
  Sys.readdir source |> Array.iter (fun name ->
    if stage_objects || not (Filename.check_suffix name ".o") then
      clone_file ~src:(Filename.concat source name) ~dst:(Filename.concat destination name))

let read_refs ~hasher ~parsed ~scope ~generated_aliases available effective_name (step : Dep_graph.Step.t) =
  let resolve_name name =
    let mapped = effective_name { step with modname = name } in
    if Names.mem mapped available then mapped else name
  in
  let dirs = scope.visible @ scope.hidden in
  let find name =
    match Names.find_opt name available with
    | Some _ as local -> local
    | None -> Interface_cache.find_in ~dirs ~filenames:[String.uncapitalize_ascii name ^ ".cmi"]
  in
  let sidecars fields ~name ~prefix =
    if step.kind = `Ml then Interface_cache.optional_file ~hasher fields ~name ~prefix ".exports"
    else Ok fields
  in
  let imports ~name path =
    let info = Cmi_format.read_cmi path in
    (* An absent CRC means a generated alias target was not loaded. *)
    if List.mem name generated_aliases then
      List.filter_map (fun (unit, crc) -> Option.map (fun _ -> unit) crc) info.cmi_crcs
    else List.map fst info.cmi_crcs
  in
  Interface_cache.fingerprints ~hasher ~parsed ~resolve_name ~find ~sidecars ~imports step

let artifact_key ~parsed ~rewriter ~tools ~scope ~generated_aliases ~effective_name ~source_path available (step : Dep_graph.Step.t) =
  let hasher = Digest_index.hasher tools.Pkg_toolchain.index in
  let* source = Interface_cache.fingerprint ~hasher "source" step.path in
  let* imported = read_refs ~hasher ~parsed ~scope ~generated_aliases available effective_name step in
  let deps = Build_cache.digest_fields "package" scope.package_keys in
  let unit = effective_name step in
  let role = match step.kind with `Mli -> "interface" | `Ml -> "implementation" in
  let key =
    Build_cache.key (["toolchain", Sha256.to_hex tools.Pkg_toolchain.fingerprint;
                     "unit", unit; "role", role; "path", source_path step.path; source]
      @ Option.fold ~none:[] ~some:Rewriter.cache_fields rewriter
      @ Ppx.Prepared.cache_fields parsed step.path
      @ deps @ imported)
  in
  Ok key

type step_output = {
  modname : string;
  kind : [ `Mli | `Ml ];
  path : string;
  prefix : string;
  object_file : string;
  hit : bool;
}

type task_output =
  | Ocaml_steps of step_output list
  | C_object of string

type node =
  | Ocaml_group of Dep_graph.Step.t list * int list
  | C_unit of int * string

module Plan = struct
  type t = {
    layout : layout;
    effective_name : Dep_graph.Step.t -> string;
    parsed : Ppx.Prepared.t;
    dag_groups : Dep_graph.Plan.group list;
    prelude_steps : Dep_graph.Step.t list;
    ending_steps : Dep_graph.Step.t list;
    all_ocaml_steps : Dep_graph.Step.t list;
    implementation_interfaces : Name_set.t;
    include_dirs : string list;
    output_dir : Dep_graph.Step.t -> string;
  }
end

let prepare ~directory ~wrapping ~exports ~sources ~unit_renames ~source_path ~rewriter ~tools ~scope =
  mkdir_p directory;
  let layout, prelude, ending =
    match wrapping with
    | Ocpkg_format.Flat -> ordinary_layout, [], []
    | Wrapped wrap -> wrapped_sources ~directory ~wrap ~exports sources
  in
  let effective_name (step : Dep_graph.Step.t) =
    match List.assoc_opt step.path unit_renames with
    | Some renamed -> renamed
    | None -> layout.map_name step.modname
  in
  let* parsed = match rewriter with
    | None -> Ok Ppx.Prepared.empty
    | Some (driver : Rewriter.t) ->
        let store = Filename.concat tools.Pkg_toolchain.cache "ppx-ast" in
        let hasher = Digest_index.hasher tools.index in
        Ppx.Prepared.load_cached ~source_path ~store ~hasher ~driver_digest:driver.digest
          (rewriter_spec driver) sources
  in
  let* dag_groups = Dep_graph.plan_build_dag ~parsed sources in
  let alias_step path = { Dep_graph.Step.modname = Pipeline.module_name_of_file path; kind = `Ml; path } in
  let prelude_steps = List.map alias_step prelude in
  let ending_steps = List.map alias_step ending in
  let all_ocaml_steps =
    prelude_steps
    @ List.concat_map (fun (g : Dep_graph.Plan.group) -> g.steps) dag_groups
    @ ending_steps
  in
  let implementation_interfaces = List.fold_left (fun set (step : Dep_graph.Step.t) ->
      match step.kind with `Ml -> set | `Mli -> Name_set.add step.modname set)
      Name_set.empty all_ocaml_steps in
  let private_dir = Filename.concat directory "private" in
  if layout.open_modules <> [] then mkdir_p private_dir;
  let private_first = if layout.open_modules = [] then [] else [private_dir] in
  let include_dirs = private_first @ (directory :: tools.Pkg_toolchain.stdlib :: scope.visible) in
  let output_dir (step : Dep_graph.Step.t) =
    if layout.public step.modname then directory else private_dir
  in
  Ok { Plan.layout; effective_name; parsed; dag_groups; prelude_steps; ending_steps;
       all_ocaml_steps; implementation_interfaces; include_dirs; output_dir }

let inspect ?verification ~tools ~scope ~wrapping ~exports ?rewriter ~sources ~directory
    ~rewrite ~interface ~implementation () =
  let* { Plan.layout; effective_name; parsed; all_ocaml_steps; implementation_interfaces;
         include_dirs; output_dir; _ } =
    prepare ~scope ~directory ~wrapping ~exports ~sources ~unit_renames:[] ~source_path:Fun.id
      ~rewriter ~tools in
  let hidden_include_dirs = scope.hidden in
  let interfaces = List.filter_map (fun (step : Dep_graph.Step.t) ->
    if step.kind = `Mli then Some (effective_name step, step.path) else None) all_ocaml_steps in
  Proof_diagnostics.run verification ~source_path:Fun.id ~interfaces (fun check ->
  Result_list.iter (fun (step : Dep_graph.Step.t) ->
    let modname = effective_name step and filename = step.path in
    let output_prefix = Filename.concat (output_dir step) (String.uncapitalize_ascii modname) in
    let open_modules =
      if List.mem step.modname layout.closed_aliases then [] else layout.open_modules in
    let no_alias_deps = layout.open_modules <> [] in
    let read = function None -> read_file filename | Some _ -> "" in
    match step.kind with
    | `Mli ->
        let* ast = Ppx.Prepared.interface parsed filename in
        Frontend.compile_interface ?ast ~include_dirs ~hidden_include_dirs ~output_prefix
          ~nostdlib:true ~no_alias_deps ~open_modules ~filename ~modname
          ~visit:(interface ~modname) (read ast)
        |> Result.map ignore |> Result.map_error (fun e -> e.Frontend.msg)
    | `Ml ->
        let* ast = Ppx.Prepared.implementation parsed filename in
        let ast = match ast with
          | Some ast -> ast
          | None -> Frontend.parse_file Parse.implementation ~filename filename in
        let interface_cmi = if Name_set.mem step.modname implementation_interfaces then
            Some (output_prefix ^ ".cmi") else None in
        Frontend.with_implementation ~ast:(rewrite ast) ~include_dirs ~hidden_include_dirs
          ~output_prefix ?interface_cmi ~emit_cmi:(Option.is_none interface_cmi)
          ~nostdlib:true ~no_alias_deps ~open_modules ~filename ~modname ""
          (fun _ impl ->
            Option.iter (fun t -> Proof_check.implementation t ~modname impl) check;
            implementation ~modname impl)
        |> Result.map_error (fun e -> e.Frontend.msg)) all_ocaml_steps)

module Contract_plan = struct
  type entry = { specs : Contracts.t list; fields : (string * string) list }

  (* Comments are absent from CMIs and prepared PPX trees. Capture their
     source once so the unit key and generated assertions always agree. *)
  let load ~source_path steps =
    Result_list.fold_left (fun entries (step : Dep_graph.Step.t) ->
      match step.kind with
      | `Ml -> Ok entries
      | `Mli ->
          let filename = source_path step.path in
          let source = read_file step.path in
          let+ specs = Contracts.parse ~filename source in
          if specs = [] then entries
          else
            let fields = ["contract_path",filename; "contracts",Sha256.to_hex (Sha256.string source)] in
            Names.add step.modname {specs; fields} entries) Names.empty steps

  let find entries (step : Dep_graph.Step.t) =
    match step.kind with `Ml -> Names.find_opt step.modname entries | `Mli -> None

  let emit entries ~parsed ~output (step : Dep_graph.Step.t) (request : Pipeline.Request.t) =
    let input = step.path in
    match find entries step with
    | None -> Pipeline.compile_prepared_to ~parsed ~kind:step.kind ~input ~output request
    | Some {specs; _} ->
        let* ast = Ppx.Prepared.implementation parsed input in
        let* ast = match ast with
          | Some ast -> Ok ast
          | None ->
              (try Ok (Frontend.parse_file Parse.implementation ~filename:request.filename input)
               with exn -> Error (Frontend.error_msg exn)) in
        let* ast = Contracts.instrument specs ast in
        let+ artifact = Pipeline.compile_file_to ~ast ~input ~output request in
        Some artifact
end

let compile ~tools ~scope ~wrapping ~exports ?cache ?(cflags = [])
    ?rewriter ?(source_path = Fun.id) ?verification ?(contracts = false) ?(unit_renames = []) ?(held = false)
    ?(stage_objects = false) ?leases ?on_event ~sources ~c_sources ~directory () =
  let* { Plan.layout; effective_name; parsed; dag_groups; prelude_steps; ending_steps;
         all_ocaml_steps; implementation_interfaces; include_dirs; output_dir } =
    prepare ~scope ~directory ~wrapping ~exports ~sources ~unit_renames ~source_path ~rewriter ~tools in
  let hide_dirs = scope.hidden in
  let stdlib_archive = Export_summary.find_archive tools.stdlib in
  let archives = Option.to_list stdlib_archive @ scope.archives in
  let local_units = List.map effective_name all_ocaml_steps in
  let summaries = Some (Export_summary.Loader.create ~archives ~exclude_units:local_units ()) in
  let runtime_flags =
    Option.to_list (Option.map (fun dir -> "-I" ^ dir) (Target.runtime_sources None)) in
  let* contracts = if contracts then Contract_plan.load ~source_path all_ocaml_steps
    else Ok Names.empty in
  let unit_key available step =
    let+ key = artifact_key ~parsed ~rewriter ~tools ~scope
        ~generated_aliases:layout.closed_aliases ~effective_name ~source_path available step in
    match Contract_plan.find contracts step with
    | None -> key
    | Some entry -> Build_cache.key (("unit", Sha256.to_hex key) :: entry.fields)
  in
  let unit_output step artifact_directory ~hit =
    let modname = effective_name step in
    let file_prefix = String.uncapitalize_ascii modname in
    let output_dir = output_dir step in
    if artifact_directory <> output_dir then copy_artifacts ~stage_objects artifact_directory output_dir;
    { modname; kind = step.kind; path = step.path;
      prefix = Filename.concat output_dir file_prefix;
      object_file = Filename.concat artifact_directory (file_prefix ^ ".o"); hit }
  in
  let local_summaries = Export_summary.Loader.create () in
  let request (step : Dep_graph.Step.t) =
    let modname = effective_name step in
    let prefix = Filename.concat (output_dir step) (String.uncapitalize_ascii modname) in
    let generated_alias = List.mem step.modname layout.closed_aliases in
    let has_mli = step.kind = `Ml && Name_set.mem step.modname implementation_interfaces in
    { (Pipeline.Request.create ~filename:(source_path step.path) ~modname) with
      include_dirs; hidden_include_dirs = hide_dirs; stdlib_dir = Some tools.stdlib;
      output_prefix = Some prefix; nostdlib = true;
      interface_cmi = (if has_mli then Some (prefix ^ ".cmi") else None);
      emit_cmi = not has_mli;
      emit_entry = false; no_alias_deps = layout.open_modules <> [];
      open_modules = if generated_alias then [] else layout.open_modules;
      target = tools.target; mode = tools.mode; debug_info = tools.debug_info;
      export_policy = Seal; summaries }
  in
  let compile_unit available local_cmis ?precomputed_key (step : Dep_graph.Step.t) =
    let modname = effective_name step in
    let output_dir = output_dir step in
    let file_prefix = String.uncapitalize_ascii modname in
    let imports unit_name =
      Option.bind (Names.find_opt unit_name local_cmis) (fun cmi ->
        Export_summary.Loader.lookup local_summaries ~unit_name ~cmi)
    in
    let write target_dir =
      let prefix = Filename.concat target_dir file_prefix in
      let request = { (request step) with output_prefix = Some prefix; imports } in
      if tools.verbose then Printf.eprintf "compile %s\n%!" request.filename;
      let ssa = prefix ^ ".ssa" in
      let* output = Contract_plan.emit contracts ~parsed ~output:(File ssa) step request in
      match output with
      | None -> Ok ()
      | Some output ->
          let obj = prefix ^ ".o" in
          let* () = Pkg_toolchain.assemble tools ssa obj in
          Sys.remove ssa;
          Pipeline.copy_interface ~prefix output;
          Export_summary.write_unit ~prefix output.exports;
          Export_summary.write_unit_object (prefix ^ ".opt");
          Ok ()
    in
    let* artifact_directory, hit = match cache with
      | None ->
          let+ () = write output_dir in (output_dir, false)
      | Some store ->
          let* key = match precomputed_key with
            | Some key -> Ok key
            | None -> unit_key available step
          in
          let+ entry = Build_cache.ensure ~hasher:(Digest_index.hasher tools.index) ~store ~key write in
          entry.directory, entry.hit
    in
    let output = unit_output step artifact_directory ~hit in
    if not hit && Pkg_parallel.Pool.jobs tools.pool = 1 then begin
      Gc.full_major ();
      Compile_profile.mark modname "collection"
    end;
    Ok output
  in
  let prelude_nodes = List.map (fun s -> Ocaml_group ([s], [])) prelude_steps in
  let prelude_len = List.length prelude_nodes in
  let dag_nodes =
    List.map (fun (g : Dep_graph.Plan.group) ->
      let deps =
        (if prelude_len > 0 then [0] else [])
        @ List.map (fun d -> prelude_len + d) g.deps
      in
      Ocaml_group (g.steps, deps)) dag_groups
  in
  let ocaml_base_len = prelude_len + List.length dag_nodes in
  let ending_nodes =
    let all_deps = List.init ocaml_base_len Fun.id in
    List.map (fun s -> Ocaml_group ([s], all_deps)) ending_steps
  in
  let c_nodes = List.mapi (fun idx file -> C_unit (idx, file)) c_sources in
  let nodes = Array.of_list (prelude_nodes @ dag_nodes @ ending_nodes @ c_nodes) in
  let total_units = List.length all_ocaml_steps + List.length c_sources in
  let emit = match on_event with Some f -> f total_units | None -> fun _ -> () in
  let observe_step (available, imports) out =
    let cmi = out.prefix ^ ".cmi" in
    let available = Names.add out.modname cmi available in
    let imports = match out.kind with
      | `Mli -> imports
      | `Ml -> Names.add out.modname cmi imports
    in
    available, imports
  in
  let snapshot = ref (Names.empty, Names.empty) in
  let node_label = function
    | Ocaml_group (step :: _, _) -> step.path
    | Ocaml_group ([], _) -> ""
    | C_unit (_, file) -> file
  in
  let deps i =
    match nodes.(i) with
    | Ocaml_group (_, ds) -> ds
    | C_unit _ -> []
  in
  let prepare i _results =
    let available, imports = !snapshot in
    match nodes.(i) with
    | C_unit (c_idx, file) ->
        let basename = Printf.sprintf "c%d_%s.o" c_idx (Filename.remove_extension (Filename.basename file)) in
        let obj = Filename.concat directory basename in
        Ok (`Run (fun _report ->
          if tools.verbose then Printf.eprintf "compile %s\n%!" file;
          let+ () = Pkg_toolchain.compile_c tools
              ~flags:(("-I" ^ Filename.dirname file) :: runtime_flags @ cflags) file obj in
          C_object obj))
    | Ocaml_group ([step], _) when Option.is_some cache -> (
        let store = Option.get cache in
        let* key = unit_key available step in
        Option.iter (fun r -> r := Build_cache.acquire_lease ~store ~key :: !r) leases;
        match Build_cache.peek ~hasher:(Digest_index.hasher tools.index) ~store ~key () with
        | Some entry ->
            let out = unit_output step entry.directory ~hit:true in
            Ok (`Ready (Ocaml_steps [out]))
        | None ->
            Ok (`Run (fun _report ->
              let+ out = compile_unit available imports ~precomputed_key:key step in
              Ocaml_steps [out])))
    | Ocaml_group (steps, _) ->
        Ok (`Run (fun _report ->
          let rec run_group ((avail, imps) as state) acc = function
            | [] -> Ok (Ocaml_steps (List.rev acc))
            | step :: rest ->
                let* out = compile_unit avail imps step in
                run_group (observe_step state out) (out :: acc) rest
          in
          run_group (available, imports) [] steps))
  in
  let on_start i = emit (Start (i, node_label nodes.(i))) in
  let on_done i = function
    | Ocaml_steps outs ->
        List.iter (fun out ->
          snapshot := observe_step !snapshot out;
          emit (Finish (i, out.path, out.hit))) outs
    | C_object _ ->
        emit (Finish (i, node_label nodes.(i), false))
  in
  let* outputs =
    Pkg_parallel.run_dag ~pool:tools.pool ~held ~index:tools.index
      ~on_start ~on_done ~deps ~prepare (Array.length nodes)
  in
  let+ () = Proof_diagnostics.verify_units verification ~source_path
      ~implementation:(Ppx.Prepared.implementation parsed) ~request all_ocaml_steps in
  let objects = ref [] in
  let units = ref [] in
  let compiled = ref 0 in
  let hits = ref 0 in
  Array.iter (function
    | Ocaml_steps outs ->
        List.iter (fun out ->
          if out.hit then incr hits else incr compiled;
          match out.kind with
          | `Mli -> ()
          | `Ml ->
              objects := out.object_file :: !objects;
              units := out.modname :: !units) outs
    | C_object obj ->
        objects := obj :: !objects;
        incr compiled) outputs;
  { objects = List.rev !objects; units = List.rev !units; compiled = !compiled; hits = !hits; parsed }
