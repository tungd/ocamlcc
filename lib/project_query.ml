open Result.Syntax

let record_effects index ~modname (impl : Typedtree.implementation) =
  let lambda = Translmod.transl_implementation modname (impl.structure, impl.coercion) in
  let resolve =
    match Anf.lower ~use_builtins:false ~collect_exports:true lambda with
    | Error _ -> (fun _ -> None)
    | Ok (program, exported) ->
        let facts = Arc_analysis.Program_facts.analyze ~exported (Anf_sccp.run program) in
        fun path ->
          let open Option.Syntax in
          let* id = List.assoc_opt path exported in
          let* _ = Ident.Map.find_opt id facts.known_funs in
          let suspends, _, raises = Arc_analysis.Program_facts.effects facts id in
          Some (raises <> Anf.No_raise, suspends)
  in
  let rec record parent path sg =
    Frontend.iter_signature_slots (fun item slot ->
      Option.iter (fun slot ->
        let path = path @ [slot] in
        let symbol = parent ^ "." ^ Ident.name (Types.signature_item_id item) in
        match item with
        | Types.Sig_module (_, _, {md_type = Mty_signature children; _}, _, _) ->
            record symbol path children
        | Sig_value (_, v, _) when (match Types.get_desc v.val_type with Tarrow _ -> true | _ -> false) ->
            let pair = resolve path in
            Semantic_index.record_effects index ~symbol
              ~raises:(Option.map fst pair) ~suspends:(Option.map snd pair)
        | _ -> ()) slot) sg
  in
  record modname [] impl.signature

let record_capabilities_for_unit index ~modname (impl : Typedtree.implementation) solved =
  let rec record parent sg =
    List.iter (fun item ->
      match item with
      | Types.Sig_module (id, _, {md_type = Mty_signature children; _}, _, _) ->
          record (parent ^ "." ^ Ident.name id) children
      | Sig_value (id, v, _) when (match Types.get_desc v.val_type with Tarrow _ -> true | _ -> false) ->
          let symbol = parent ^ "." ^ Ident.name id in
          Option.iter (fun summary ->
            Semantic_index.record_capabilities index ~symbol summary)
            (Capability_analysis.find solved symbol)
      | _ -> ()) sg
  in
  record modname impl.signature

let index ?source_root ~holes ~tests ~review workspace =
  let index = Semantic_index.create () in
  let rewrite = if holes then Semantic_index.prepare_holes else Fun.id in
  let caps = Capability_analysis.create () in
  let cap_units = ref [] in
  let implementation ~modname (unit : Typedtree.implementation) =
    Semantic_index.implementation index ~modname unit.structure unit.signature;
    if review then begin
      record_effects index ~modname unit;
      Capability_analysis.add_implementation caps ~modname unit.structure unit.signature;
      cap_units := (modname, unit) :: !cap_units
    end
  in
  let interface ~modname sg =
    Semantic_index.interface index ~modname sg;
    if review then begin
      let filename = !Location.input_name in
      match Contracts.parse ~filename (Sys_util.read_file filename) with
      | Error reason -> Location.raise_errorf "%s" reason
      | Ok contracts ->
          List.iter (fun (c : Contracts.t) ->
            Semantic_index.record_contract index ~symbol:(modname ^ "." ^ c.name)
              (Contracts.canonical c)) contracts
    end
  in
  let on_test ~name ~modname (unit : Typedtree.implementation) =
    let file = !Location.input_name in
    Semantic_index.record_test index ~file ~name;
    Semantic_index.implementation index ~modname:("test:" ^ name ^ "." ^ modname)
      unit.structure []
  in
  let on_contracts =
    if review then
      Some (fun store ->
        List.iter (fun (canonical, display, summary) ->
          Capability_analysis.add_import caps ~canonical ~display summary)
          (Library_contracts.capability_imports store))
    else None
  in
  let on_test = if tests then Some on_test else None in
  let+ () = Misc.protect_refs [Misc.R (Clflags.keep_docs, true)] (fun () ->
    Workspace.inspect workspace ?source_root ?on_contracts ?on_test ~rewrite
      ~interface ~implementation ()) in
  if review then begin
    let solved = Capability_analysis.solve caps in
    List.iter (fun (modname, unit) ->
      record_capabilities_for_unit index ~modname unit solved) !cap_units
  end;
  index

let run workspace ?(compact = false) ~json command target =
  if command = "diff" then
    Semantic_review.run ~root:workspace.Pkg_project.root ~revision:target ~compact ~json
      ~inspect:(fun source_root -> index ~source_root ~holes:false ~tests:true ~review:true workspace)
  else
  let* index = index ~holes:(command = "holes") ~tests:(command = "impact")
    ~review:(command = "context") workspace in
  Semantic_index.query index ~compact ~json command target
