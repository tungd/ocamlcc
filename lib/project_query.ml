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

let capability_symbols ~modname signature acc =
  let rec record parent acc sg =
    List.fold_left (fun acc -> function
      | Types.Sig_module (id, _, {md_type = Mty_signature children; _}, _, _) ->
          record (parent ^ "." ^ Ident.name id) acc children
      | Sig_value (id, v, _) when (match Types.get_desc v.val_type with Tarrow _ -> true | _ -> false) ->
          (parent ^ "." ^ Ident.name id) :: acc
      | _ -> acc) acc sg
  in
  record modname acc signature

let index ?source_root ?(checks=[]) ~holes ~tests ~review workspace =
  let index = Semantic_index.create () in
  let rewrite = if holes then Semantic_index.prepare_holes else Fun.id in
  let caps = match checks with
    | [] -> Capability_analysis.create ()
    | (_, first) :: _ -> Proof_check.capabilities first in
  let each action = List.iter (fun (_, check) -> action check) checks in
  let symbols = ref [] in
  let implementation ~modname (unit : Typedtree.implementation) =
    Semantic_index.implementation index ~modname unit.structure unit.signature;
    if review then begin
      if checks = [] then
        Capability_analysis.add_implementation caps ~modname unit.structure unit.signature
      else each (fun check -> Proof_check.implementation ~streaming:true check ~modname unit);
      record_effects index ~modname unit;
      symbols := capability_symbols ~modname unit.signature !symbols
    end
  in
  let interface ~modname sg =
    Semantic_index.interface index ~modname sg;
    if review then begin
      let filename = !Location.input_name in
      match Contracts.parse ~filename (Sys_util.read_file filename) with
      | Error reason -> Location.raise_errorf "%s" reason
      | Ok contracts ->
          each (fun check -> Proof_check.declare check ~modname contracts);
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
        if checks <> [] then each (Library_contracts.import store) else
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
    let solved = Capability_analysis.solve ~fingerprints:false caps in
    List.iter (fun symbol ->
      Option.iter (Semantic_index.record_capabilities index ~symbol)
        (Capability_analysis.find solved symbol)) !symbols;
    index, Some solved
  end else index, None

let run workspace ?(compact = false) ?bits ~json command target =
  if command = "diff" then begin
    let root = workspace.Pkg_project.root in
    let session = lazy (Proof_solver.create ~root
        ~timeout_ms:Proof_solver.default_timeout_ms ~export:None) in
    let solver () = Lazy.force session in
    let inspect source_root =
      let widths = match bits with None -> [63; 31] | Some bits -> [bits] in
      let checks = List.mapi (fun i bits ->
        bits, Proof_check.create ~values_only:(i <> 0) ~bits ()) widths in
      let+ index, capabilities =
        index ~source_root ~checks ~holes:false ~tests:true ~review:true workspace in
      let findings = List.map (fun (bits, check) ->
        bits, Proof_check.verify ?capabilities ~solver check) checks in
      index, findings
    in
    Semantic_review.run ~root ~revision:target ~compact ~json ~inspect
  end else
  let* index, _ = index ~holes:(command = "holes") ~tests:(command = "impact")
    ~review:(command = "context") workspace in
  Semantic_index.query index ~compact ~json command target
