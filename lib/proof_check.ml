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
    else String.concat " " (List.map (fun (k,v) -> k ^ "=" ^ v) f.inputs)
end

module Definition = struct
  type t = {
    symbol : string;
    spec : Contracts.t;
    mutable values : (IR.obligation list, Location.t * string) result option;
  }

  let has_resources d = Option.is_some (Resource_analysis.signature_of_contract d.spec)
end

type t = {
  bits : int;
  selected : string option;
  by_module : (string, Definition.t) Hashtbl.t;
  mutable work : Definition.t list;
  mutable has_needs : bool;
  caps : Capability_analysis.t;
  resources : Resource_analysis.t;
}

let create ?symbol ~bits () =
  { bits; selected = symbol; by_module = Hashtbl.create 8; work = []; has_needs = false;
    caps = Capability_analysis.create (); resources = Resource_analysis.create () }

let import_capability t = Capability_analysis.add_import t.caps
let import_resource t = Resource_analysis.add_signature t.resources
let has_work t = t.work <> []
let needs_body t ~modname = t.has_needs || Hashtbl.mem t.by_module modname
let needs_imports t = t.has_needs || List.exists Definition.has_resources t.work

let declare t ~modname specs =
  List.iter (fun (spec : Contracts.t) ->
    Resource_analysis.add_contract t.resources ~modname spec;
    let symbol = modname ^ "." ^ spec.name in
    if t.selected = None || t.selected = Some symbol then begin
      if spec.needs <> None then t.has_needs <- true;
      let values =
        if spec.requires = [] && spec.ensures = [] && spec.writes = None then None
        else Some (Error (spec.loc, "missing implementation"))
      in
      let def = { Definition.symbol; spec; values } in
      t.work <- def :: t.work;
      Hashtbl.add t.by_module modname def
    end) specs

let implementation ?(streaming = false) t ~modname (impl : Typedtree.implementation) =
  if streaming || t.has_needs then
    Capability_analysis.add_implementation t.caps ~modname impl.structure impl.signature;
  let defs = Hashtbl.find_all t.by_module modname in
  if List.exists Definition.has_resources defs then
    Resource_analysis.add_implementation t.resources ~modname impl.structure impl.signature;
  List.iter (fun (def : Definition.t) ->
    if Option.is_some def.values then
      def.values <- Some (try
        (* The implementation's exported signature includes any .mli constraint. *)
        Proof_lower.check_signature def.spec impl.signature;
        Ok (Proof_lower.lower t.bits def.spec impl)
      with IR.Unsupported (loc, reason) -> Error (loc, reason))) defs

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

let verify ?cache ~solver t =
  let caps = lazy (Capability_analysis.solve ~fingerprints:(Option.is_some cache) t.caps) in
  let resources = Resource_analysis.solve t.resources in
  let solver = lazy (solver ()) in
  let findings = ref [] in
  let verify_definition { Definition.symbol; spec; values } =
    let report loc kind status ?(cached=false) ?(inputs=[]) ?(via=[]) ?(forbidden=[])
        ?(unknowns=[]) ?(assumptions=[]) reason =
      findings := { Finding.symbol; spec; loc; kind; status; cached; inputs;
                    via; forbidden; unknowns; assumptions; reason } :: !findings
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
     | Some { status; reason; paths } -> report spec.loc "resource" status ~via:paths reason
     | None when Option.is_some (Resource_analysis.signature_of_contract spec) ->
         report spec.loc "resource" "unsupported" "missing or unsupported resource implementation"
     | None -> ());
    match values with
    | None -> ()
    | Some (Error (loc, reason)) -> report loc "implementation" "unsupported" reason
    | Some (Ok []) -> if spec.writes <> None then report spec.loc "writes" "proved" ""
    | Some (Ok checks) ->
        (* SMT operations are total. Later obligations cannot rely on a
           failed guard, invariant or safety check. Other definitions can. *)
        let prerequisite = ref None in
        List.iter (fun (c : IR.obligation) ->
          match !prerequisite with
          | Some kind -> report c.loc c.kind "blocked" ("unresolved " ^ kind)
          | None ->
              let record status ?cached ?inputs reason =
                if status <> "proved" && c.kind <> "ensures" then prerequisite := Some c.kind;
                report c.loc c.kind status ?cached ?inputs reason
              in
              let result = Result.bind (Lazy.force solver) (fun solver ->
                Proof_solver.solve ~feasibility:c.feasibility solver ~name:(symbol ^ "-" ^ c.kind)
                  ~inputs:c.inputs ~smt:c.smt) in
              match result with
              | Error reason -> record "unknown" reason
              | Ok (Proof_solver.Unknown reason, _) -> record "unknown" reason
              | Ok (Inconsistent, _) ->
                  record "inconsistent" "unsatisfiable preconditions"
              | Ok (Proved, cached) ->
                  record "proved" ~cached (if c.feasibility then "satisfiable preconditions" else "")
              | Ok (Counterexample inputs, _) -> record "counterexample" ~inputs "") checks
  in
  List.iter verify_definition (List.rev t.work);
  List.rev !findings
