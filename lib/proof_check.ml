module IR = Proof_ir

module Finding = struct
  type t = {
    symbol : string;
    spec : Contracts.t;
    loc : Location.t;
    kind : string;
    status : string;
    cached : bool;
    inputs : (string * string) list;
    via : string list;
    forbidden : string list;
    unknowns : string list;
    assumptions : string list;
    reason : string;
  }

  let resolved f = f.status = "proved" || f.status = "conditional"
  let detail f =
    if f.reason <> "" then f.reason
    else
      let values = List.map (fun (k,v) -> k ^ "=" ^ v) f.inputs in
      String.concat " " (f.via @ values)
end

type imported =
  | External of string
  | Bodies of { native : Proof_lower.body; embedded : Proof_lower.body }

module Definition = struct
  type values = Absent | Assumed of string | Body of Proof_lower.body | Caller of Proof_lower.caller
  type t = {
    symbol : string;
    spec : Contracts.t;
    cmi : string option;
    mutable values : values;
  }

  let has_resources d = Option.is_some (Resource_analysis.signature_of_contract d.spec)
end

type t = {
  bits : int;
  values_only : bool;
  selected : string option;
  by_module : (string, Definition.t) Hashtbl.t;
  by_symbol : (string, Definition.t) Hashtbl.t;
  mutable work : Definition.t list;
  mutable has_needs : bool;
  mutable has_requires : bool;
  caps : Capability_analysis.t;
  resources : Resource_analysis.t;
}

let create ?symbol ?(values_only=false) ~bits () =
  { bits; values_only; selected = symbol; by_module = Hashtbl.create 8; by_symbol = Hashtbl.create 16;
    work = []; has_needs = false; has_requires = false;
    caps = Capability_analysis.create (); resources = Resource_analysis.create () }

let capabilities t = t.caps
let import_capability t ~canonical ~display summary =
  if not t.values_only then Capability_analysis.add_import t.caps ~canonical ~display summary
let import_resource t ~canonical ~cmi ~proof signature =
  if not t.values_only then Resource_analysis.add_import t.resources ~canonical ~cmi ~proof signature
let import_value t ~symbol ~aliases ~cmi spec evidence =
  if spec.Contracts.requires <> [] then t.has_requires <- true;
  let values = match evidence with
    | External reason -> Definition.Assumed reason
    | Bodies {native; embedded} -> Definition.Body (if t.bits = 31 then embedded else native)
  in
  let def = {Definition.symbol; spec; cmi=Some cmi; values} in
  List.iter (fun name ->
    match Hashtbl.find_opt t.by_symbol name with
    | Some {cmi=None; _} -> ()
    | _ -> Hashtbl.replace t.by_symbol name def) (symbol :: aliases)

let has_work t = t.work <> []
let checks_callers t = t.has_requires
let needs_body t ~modname = t.has_needs || t.has_requires || Hashtbl.mem t.by_module modname
let needs_imports t =
  t.has_needs || List.exists (fun d -> Definition.has_resources d || d.values <> Definition.Absent) t.work

let declare t ~modname specs =
  List.iter (fun (spec : Contracts.t) ->
    if spec.requires <> [] then t.has_requires <- true;
    if not t.values_only then Resource_analysis.add_contract t.resources ~modname spec;
    let symbol = modname ^ "." ^ spec.name in
    (* Selection limits the report, never the available evidence. *)
    let values =
      if spec.requires = [] && spec.ensures = [] && spec.writes = None then Definition.Absent
      else Definition.Body (Error (spec.loc, "missing implementation"))
    in
    let def = { Definition.symbol; spec; cmi=None; values } in
    Hashtbl.add t.by_module modname def;
    Hashtbl.replace t.by_symbol symbol def;
    if t.selected = None || t.selected = Some symbol then begin
      if spec.needs <> None then t.has_needs <- true;
      t.work <- def :: t.work
    end) specs

let lookup t name =
  match Hashtbl.find_opt t.by_symbol name with
  | None -> None
  | Some {symbol; spec; cmi=None; _} -> Some (symbol, spec)
  | Some {symbol; spec; cmi=Some path; _} ->
      if Frontend.matches_cmi ~symbol:name path then Some (symbol, spec) else None

let implementation ?(streaming = false) t ~modname (impl : Typedtree.implementation) =
  if not t.values_only && (streaming || t.has_needs) then
    Capability_analysis.add_implementation t.caps ~modname impl.structure impl.signature;
  let defs = Hashtbl.find_all t.by_module modname in
  let resolve = Proof_lower.resolver ~modname ~lookup:(lookup t) impl in
  if not t.values_only && List.exists Definition.has_resources defs then
    Resource_analysis.add_implementation t.resources ~modname impl.structure impl.signature;
  List.iter (fun (def : Definition.t) ->
    if def.values <> Absent then
      def.values <- Body (Proof_lower.checked ~resolve t.bits def.spec impl)) defs;
  if t.has_requires then begin
    let find public name =
      if public then List.find_opt (fun (d : Definition.t) -> d.spec.name = name) defs
      else None in
    let skip ~public name =
      (t.selected <> None && t.selected <> Some (modname ^ "." ^ name)) ||
      match find public name with Some d -> d.values <> Absent | None -> false in
    List.iter (fun (caller : Proof_lower.caller) ->
      let spec = caller.spec in
      let symbol = modname ^ "." ^ spec.name in
      t.work <- {Definition.symbol; spec; cmi=None; values=Caller caller} :: t.work)
      (Proof_lower.call_sites ~resolve ~skip ~bits:t.bits impl)
  end

let capability results symbol allowed =
  let verdict status reason via forbidden unknowns assumptions =
    { Summary_cache.status; reason; via; forbidden; unknowns; assumptions }
  in
  match Capability_analysis.find results symbol with
  | None -> verdict "unsupported" "missing implementation" [] [] [] []
  | Some { capabilities; unknowns; assumptions } ->
      let forbidden = List.filter (fun (c, _) -> not (List.mem c allowed)) capabilities in
      let path p = if p = [] then "" else " via " ^ Capability_analysis.format_path p in
      let unknowns =
        List.map (fun (u : Capability_analysis.unknown_edge) -> u.reason ^ path u.path) unknowns
      in
      if forbidden <> [] then
        let names = List.map (fun (c, _) -> Contracts.capability_name c) forbidden in
        let via = List.filter_map (function
          | _, [] -> None
          | _, p -> Some (Capability_analysis.format_path p)) forbidden in
        let reason = List.map (fun (c,p) -> "+" ^ Contracts.capability_name c ^ path p)
            forbidden |> String.concat "; " in
        verdict "conflict" reason via names unknowns assumptions
      else if unknowns <> [] then
        verdict "unknown" (String.concat "; " unknowns) [] [] unknowns assumptions
      else if assumptions <> [] then
        verdict "conditional" ("assuming " ^ String.concat "; " assumptions) [] [] [] assumptions
      else verdict "proved" "" [] [] [] []

let finding (def : Definition.t) loc kind status ?(cached=false) ?(inputs=[])
    ?(via=[]) ?(forbidden=[]) ?(unknowns=[]) ?(assumptions=[]) reason =
  { Finding.symbol=def.symbol; spec=def.spec; loc; kind; status; cached; inputs;
    via; forbidden; unknowns; assumptions; reason }

module Values = struct
  type state = Visiting | Finished of Finding.t list

  let under assumptions (f : Finding.t) =
    let assumptions = List.sort_uniq String.compare (f.assumptions @ assumptions) in
    if assumptions = [] then f
    else if f.status = "proved" then
      { f with assumptions; status="conditional"; reason="assuming " ^ String.concat "; " assumptions }
    else { f with assumptions }

  let check solver (def : Definition.t) (c : IR.obligation) =
    let via = Option.to_list c.callee in
    let record = finding def c.loc c.kind ~via in
    let result = Result.bind (Lazy.force solver) (fun solver ->
      Proof_solver.solve ~feasibility:c.feasibility solver ~name:(def.symbol ^ "-" ^ c.kind)
        ~inputs:c.inputs ~smt:c.smt) in
    match result with
    | Error reason | Ok (Proof_solver.Unknown reason, _) -> record "unknown" reason
    | Ok (Inconsistent, _) -> record "inconsistent" "unsatisfiable preconditions"
    | Ok (Proved, cached) ->
        record "proved" ~cached (if c.feasibility then "satisfiable preconditions" else "")
    | Ok (Counterexample inputs, _) -> record "counterexample" ~inputs ""

  (* Lowered checks are immutable. Evaluate the reachable graph once per
     solver session, even on a warm caller cache hit. A cycle is no proof. *)
  let verifier t solver =
    let states = Hashtbl.create 16 in
    let rec verify (def : Definition.t) =
      match Hashtbl.find_opt states def.symbol with
      | Some (Finished results) -> results
      | Some Visiting -> [finding def def.spec.loc "call" "unsupported" "cyclic value contracts"]
      | None ->
          Hashtbl.add states def.symbol Visiting;
          let results = body def in
          Hashtbl.replace states def.symbol (Finished results);
          results
    and body (def : Definition.t) =
      match def.values with
      | Absent -> []
      | Assumed reason ->
          [finding def def.spec.loc "external" "conditional" ~assumptions:[reason] reason]
      | Caller {checks=Error (loc, reason); _}
      | Body (Error (loc, reason)) -> [finding def loc "implementation" "unsupported" reason]
      | Caller {checks=Ok steps; approximation=Some reason; _} ->
          run def None [] steps |> List.map (fun (f : Finding.t) ->
            if f.status = "counterexample" then {f with status="unsupported"; inputs=[]; reason}
            else f)
      | Caller {checks=Ok steps; approximation=None; _} -> run def None [] steps
      | Body (Ok []) -> [finding def def.spec.loc "writes" "proved" ""]
      | Body (Ok steps) -> run def None [] steps
    and use def loc symbol spec =
      let record = finding def loc "call" ~via:[symbol] in
      match Hashtbl.find_opt t.by_symbol symbol with
      | None -> record "blocked" ("missing value contract for " ^ symbol)
      | Some callee when callee.spec <> spec ->
          record "blocked" ("ambiguous value contract for " ^ symbol)
      | Some callee ->
          let results = verify callee in
          match List.find_opt (fun f -> not (Finding.resolved f)) results with
          | Some f ->
              record "blocked" (String.concat " " [symbol; f.kind; f.status; Finding.detail f]
                                |> String.trim)
          | None when results = [] -> record "blocked" ("no proof for " ^ symbol)
          | None ->
              let assumptions = List.concat_map (fun (f : Finding.t) -> f.assumptions) results in
              let cached = List.for_all (fun (f : Finding.t) -> f.cached) results in
              under assumptions (record "proved" ~cached "")
    and run def prerequisite assumptions = function
      | [] -> []
      | step :: rest ->
          let result = match prerequisite, step with
            | Some kind, IR.Check c -> finding def c.loc c.kind "blocked" ("unresolved " ^ kind)
            | Some kind, Use {loc; _} ->
                finding def loc "call" "blocked" ("unresolved " ^ kind)
            | None, Check c -> check solver def c
            | None, Use {loc; symbol; spec} -> use def loc symbol spec
          in
          let result = under assumptions result in
          let prerequisite =
            if prerequisite = None && not (Finding.resolved result) && result.kind <> "ensures"
            then Some result.kind else prerequisite in
          result :: run def prerequisite result.assumptions rest
    in
    (* Only declared definitions can be dependencies. Distinct anonymous
       or shadowed callers may have the same printed name. *)
    fun (def : Definition.t) ->
      match Hashtbl.find_opt t.by_symbol def.symbol with
      | Some declared when declared == def -> verify def
      | _ -> body def
end

let verify ?cache ?capabilities ~solver t =
  let caps = lazy (match capabilities with
    | Some results -> results
    | None -> Capability_analysis.solve ~fingerprints:(Option.is_some cache) t.caps) in
  let resources = Resource_analysis.solve t.resources in
  let values = Values.verifier t (lazy (solver ())) in
  let verify_definition ({ Definition.symbol; spec; _ } as def) =
    if t.values_only || (match def.values with Caller _ -> true | _ -> false) then values def else
    let findings = ref [] in
    let report loc kind status ?cached ?via ?forbidden ?unknowns ?assumptions reason =
      findings := finding def loc kind status ?cached ?via ?forbidden ?unknowns ?assumptions reason :: !findings
    in
    Option.iter (fun ({ caps = allowed; loc } : Contracts.needs_clause) ->
      let results = Lazy.force caps in
      let compute () = capability results symbol allowed in
      let v, cached = match cache with
        | None -> compute (), false
        | Some (cache, imports_digest) ->
            let body_digest = Option.value ~default:"missing"
              (Capability_analysis.definition_fingerprint results symbol) in
            let key = Summary_cache.key ~target_bits:t.bits ~symbol
                ~contract:(Contracts.canonical spec) ~body_digest ~imports_digest in
            match Summary_cache.lookup cache ~key with
            | Some v -> v, true
            | None ->
                let v = compute () in
                Summary_cache.store cache ~key v;
                v, false
      in
      report loc "needs" v.status ~cached ~via:v.via ~forbidden:v.forbidden
        ~unknowns:v.unknowns ~assumptions:v.assumptions v.reason) spec.needs;
    (match Resource_analysis.find resources symbol with
     | Some { status; reason; paths; assumptions } ->
         report spec.loc "resource" status ~via:paths ~assumptions reason
     | None when Option.is_some (Resource_analysis.signature_of_contract spec) ->
         report spec.loc "resource" "unsupported" "missing or unsupported resource implementation"
     | None -> ());
    List.rev_append !findings (values def)
  in
  List.concat_map verify_definition (List.rev t.work)
