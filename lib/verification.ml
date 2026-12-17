open Result.Syntax
module IR = Proof_ir

type options = {
  json : bool;
  compact : bool;
  bits : int;
  timeout_ms : int;
  export : string option;
  symbol : string option;
}

let rec options o = function
  | [] -> Ok o
  | "--json" :: rest -> options {o with json=true} rest
  | "--compact" :: rest -> options {o with compact=true} rest
  | "--target" :: ("native" | "embedded" as target) :: rest ->
      options {o with bits=(if target = "native" then 63 else 31)} rest
  | "--export" :: path :: rest -> options {o with export=Some path} rest
  | "--timeout-ms" :: n :: rest ->
      (match int_of_string_opt n with
       | Some n when n > 0 -> options {o with timeout_ms=n} rest
       | _ -> Error "expected a positive timeout in milliseconds")
  | arg :: rest when not (String.starts_with ~prefix:"-" arg) && o.symbol = None ->
      options {o with symbol=Some arg} rest
  | _ -> Error "expected prove [Module.function] [--target native|embedded] [--timeout-ms N] [--export DIR] [--compact] [--json]"

let imports_digest store =
  let entries =
    Library_contracts.entries store
    |> List.sort (fun (a : Library_contracts.entry) b -> String.compare a.symbol b.symbol)
    |> List.map (fun (e : Library_contracts.entry) ->
         Printf.sprintf "%s|%s|%s|%s|%s|%s" e.symbol (Contracts.canonical e.spec)
           (Library_contracts.origin_string e.origin)
           (Option.fold ~none:"" ~some:Library_contracts.evidence_string e.needs_evidence)
           (Option.fold ~none:"" ~some:Library_contracts.evidence_string e.value_evidence)
           (String.concat ";" e.assumptions))
  in
  Sha256.to_hex (Sha256.string (String.concat "\n" entries))

let collect workspace opts =
  let specs = Hashtbl.create 8 and work = ref [] in
  let caps = Capability_analysis.create () in
  let resources = Resource_analysis.create () in
  let imported_digest = ref (imports_digest Library_contracts.empty) in
  let interface ~modname (sg : Typedtree.signature) =
    let filename = !Location.input_name in
    match Contracts.parse ~filename (Sys_util.read_file filename) with
    | Error reason -> Location.raise_errorf "%s" reason
    | Ok contracts ->
        List.iter (fun (spec : Contracts.t) ->
          Resource_analysis.add_contract resources ~modname spec;
          let symbol = modname ^ "." ^ spec.name in
          if opts.symbol = None || opts.symbol = Some symbol then begin
            let has_value_clauses =
              spec.requires <> [] || spec.ensures <> [] || spec.writes <> None
            in
            let value_work = ref (
              if has_value_clauses then Some (Error (spec.loc, "missing implementation"))
              else None)
            in
            work := (symbol, spec, value_work) :: !work;
            if has_value_clauses then
              try
                Proof_lower.check_signature spec sg.sig_type;
                Hashtbl.add specs modname (spec, value_work)
              with IR.Unsupported (loc, reason) -> value_work := Some (Error (loc, reason))
          end) contracts in
  let implementation ~modname (impl : Typedtree.implementation) =
    Capability_analysis.add_implementation caps ~modname impl.structure impl.signature;
    Resource_analysis.add_implementation resources ~modname impl.structure impl.signature;
    List.iter (fun (spec, value_work) ->
      value_work := Some (try Ok (Proof_lower.lower opts.bits spec impl)
        with IR.Unsupported (loc, reason) -> Error (loc, reason))) (Hashtbl.find_all specs modname) in
  let on_contracts store =
    imported_digest := imports_digest store;
    List.iter (fun (canonical, display, summary) ->
      Capability_analysis.add_import caps ~canonical ~display summary)
      (Library_contracts.capability_imports store);
    List.iter (fun (e : Library_contracts.entry) ->
      Option.iter (fun s ->
        Resource_analysis.add_signature resources ~canonical:e.symbol s;
        List.iter (fun alias -> Resource_analysis.add_signature resources ~canonical:alias s) e.aliases)
        (Resource_analysis.signature_of_contract e.spec))
      (Library_contracts.entries store)
  in
  let* () = Workspace.inspect workspace ~on_contracts ~interface ~implementation () in
  if !work = [] then Error "no matching interface contracts"
  else Ok (List.rev !work, Capability_analysis.solve caps, Resource_analysis.solve resources, !imported_digest)

let run workspace args =
  let started = Unix.gettimeofday () in
  let* opts = options {json=false; compact=false; bits=63; timeout_ms=10000; export=None; symbol=None} args in
  let* work, cap_results, res_results, imp_digest = collect workspace opts in
  let* sum_cache = Summary_cache.create ~root:workspace.root in
  let solver_state = ref None in
  let get_solver () =
    match !solver_state with
    | Some s -> Ok s
    | None ->
        let+ s = Proof_solver.create ~root:workspace.root ~timeout_ms:opts.timeout_ms ~export:opts.export in
        solver_state := Some s;
        s
  in
  let failed = ref false and results = ref [] in
  let reused = ref 0 and computed = ref 0 in
  let verify (symbol, (spec : Contracts.t), value_work) =
    let report (loc : Location.t) kind status cached inputs ?(via = []) ?(forbidden = []) ?(unknowns = []) ?(assumptions = []) reason =
      if status <> "proved" && status <> "conditional" then failed := true;
      let summary =
        { Semantic_summary.symbol;
          fact = (if reason <> "" then reason else kind ^ ": " ^ Contracts.canonical spec);
          status;
          location = Some loc;
          path = (match via with p :: _ -> Some p | [] -> None);
          caller_count = 0;
          test_count = 0 }
      in
      let result = if opts.json then
        Tool_json.(object_ [
          "symbol", string symbol; "kind", string kind; "status", string status;
          "location", location loc; "int_bits", int opts.bits; "cached", string_of_bool cached;
          "contract", string (Contracts.canonical spec); "reason", string reason;
          "via", list string via; "forbidden", list string forbidden;
          "unknowns", list string unknowns; "assumptions", list string assumptions;
          "summary", Semantic_summary.to_json summary;
          "inputs", object_ (List.map (fun (k,v) -> k,string v) inputs)])
        else if opts.compact then
          Semantic_summary.format_compact summary ^ (if cached then " (cached)" else "")
        else
          let pos = loc.loc_start in
          let model = List.map (fun (k,v) -> k ^ "=" ^ v) inputs in
          Printf.sprintf "%s:%d:%d %s %s (%d-bit) %s%s%s"
            pos.pos_fname pos.pos_lnum (pos.pos_cnum - pos.pos_bol) symbol kind opts.bits status
            (if cached then " (cached)" else "")
            (String.concat "" (List.map ((^) " ") (if reason = "" then model else [reason]))) in
      results := result :: !results
    in
    (match spec.needs with
     | None -> ()
     | Some { caps = allowed; loc } ->
         let body_digest =
           Option.value ~default:"missing" (Capability_analysis.definition_fingerprint cap_results symbol)
         in
         let ckey =
           Summary_cache.key ~target_bits:opts.bits ~symbol
             ~contract:(Contracts.canonical spec) ~body_digest ~imports_digest:imp_digest
         in
         match Summary_cache.lookup sum_cache ~key:ckey with
         | Some hit ->
             incr reused;
             report loc "needs" hit.status true [] ~via:hit.via ~forbidden:hit.forbidden
               ~unknowns:hit.unknowns ~assumptions:hit.assumptions hit.reason
         | None ->
             incr computed;
             let emit status reason via forbidden unknowns assumptions =
               Summary_cache.store sum_cache ~key:ckey
                 { status; reason; via; forbidden; unknowns; assumptions };
               report loc "needs" status false [] ~via ~forbidden ~unknowns ~assumptions reason
             in
             match Capability_analysis.find cap_results symbol with
             | None ->
                 emit "unsupported" "missing implementation" [] [] [] []
             | Some { capabilities; unknowns; assumptions } ->
                 let forbidden =
                   List.filter (fun (c, _) -> not (List.mem c allowed)) capabilities
                 in
                 let unk_strs =
                   List.map (fun (u : Capability_analysis.unknown_edge) ->
                     if u.path = [] then u.reason
                     else u.reason ^ " via " ^ Capability_analysis.format_path u.path) unknowns
                 in
                 if forbidden <> [] then
                   let forbidden_names = List.map (fun (c, _) -> Contracts.capability_name c) forbidden in
                   let via =
                     List.filter_map (fun (_, p) ->
                       if p = [] then None else Some (Capability_analysis.format_path p)) forbidden
                   in
                   let reason =
                     List.map (fun (c, p) ->
                       let tag = "+" ^ Contracts.capability_name c in
                       if p = [] then tag else tag ^ " via " ^ Capability_analysis.format_path p)
                       forbidden
                     |> String.concat "; "
                   in
                   emit "conflict" reason via forbidden_names unk_strs assumptions
                 else if unknowns <> [] then
                   emit "unknown" (String.concat "; " unk_strs) [] [] unk_strs assumptions
                 else if assumptions <> [] then
                   emit "conditional" ("assuming " ^ String.concat "; " assumptions) [] [] [] assumptions
                 else
                   emit "proved" "" [] [] [] []);
    (match Resource_analysis.find res_results symbol with
     | None -> ()
     | Some { status; reason; paths } ->
         incr computed;
         report spec.loc "resource" status false [] ~via:paths reason);
    match !value_work with
    | None -> Ok ()
    | Some (Error (loc, reason)) -> report loc "implementation" "unsupported" false [] reason; Ok ()
    | Some (Ok []) ->
        if spec.writes <> None then report spec.loc "writes" "proved" false [] "";
        Ok ()
    | Some (Ok checks) ->
        let* solver = get_solver () in
        (* SMT operations are total. If a guard, invariant or safety check
           fails, later obligations cannot use the modeled result. *)
        let prerequisite = ref None in
        Sys_util.Result_list.iter (fun (c : IR.obligation) ->
          match !prerequisite with
          | Some kind -> report c.loc c.kind "blocked" false [] ("unresolved " ^ kind); Ok ()
          | None ->
          let name = symbol ^ "-" ^ c.kind in
          let+ outcome, cached = Proof_solver.solve solver ~name ~inputs:c.inputs ~smt:c.smt in
          if cached then incr reused else incr computed;
          let record status cached inputs reason =
            if status <> "proved" && c.kind <> "ensures" then prerequisite := Some c.kind;
            report c.loc c.kind status cached inputs reason in
          match outcome, c.feasibility with
          | Proof_solver.Unknown reason, _ -> record "unknown" false [] reason
          | Proved, true -> record "inconsistent" false [] "unsatisfiable preconditions"
          | Counterexample _, true -> record "proved" false [] "satisfiable preconditions"
          | Proved, false -> record "proved" cached [] ""
          | Counterexample values, false -> record "counterexample" false values "") checks
  in
  let* () = Sys_util.Result_list.iter verify work in
  let elapsed_ms = int_of_float ((Unix.gettimeofday () -. started) *. 1000.0) in
  let results = List.rev !results in
  let stats =
    Tool_json.object_ [
      "reused", Tool_json.int !reused;
      "computed", Tool_json.int !computed;
      "elapsed_ms", Tool_json.int elapsed_ms;
    ]
  in
  print_endline (if opts.json then Tool_json.(object_ ["obligations",list Fun.id results; "summary_stats", stats])
    else String.concat "\n" results);
  if !failed then Error "unresolved proof obligations" else Ok ()
