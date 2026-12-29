open Result.Syntax

module Snapshot = struct
  let source path =
    path = "ocpkg.mod" || path = "ocpkg.lock" ||
    Filename.check_suffix path ".ml" || Filename.check_suffix path ".mli"

  (* Use raw blobs. A checkout could run repository filters, overwrite
     uncommitted work or include symlinks escaping the temporary directory. *)
  let copy ~root ~directory entry =
    match String.index_opt entry '\t' with
    | None -> if entry = "" then Ok () else Error "malformed git tree entry"
    | Some tab ->
        let path = String.sub entry (tab + 1) (String.length entry - tab - 1) in
        if not (source path) then Ok () else
        let unsafe = function "" | "." | ".." | ".git" -> true | _ -> false in
        if not (Filename.is_relative path) || List.exists unsafe (String.split_on_char '/' path)
        then Error ("unsafe snapshot path: " ^ path) else
        match String.split_on_char ' ' (String.sub entry 0 tab) with
        | [("100644" | "100755"); "blob"; hash] ->
            let file = Filename.concat directory path in
            Sys_util.mkdir_p (Filename.dirname file);
            Sys_util.run_cmd ~verbose:false ~stdout_file:file "git"
              ["-C"; root; "cat-file"; "blob"; hash]
        | _ -> Error ("snapshot source must be a regular file: " ^ path)

  let inspect ~root ~revision inspect =
    let git args = Sys_util.capture_cmd "git" ("-C" :: root :: args) in
    let* tree = git ["rev-parse"; "--verify"; "--end-of-options"; revision ^ "^{tree}"] in
    let* entries = git ["ls-tree"; "-rz"; tree; "--"; "."] in
    Sys_util.with_temp_dir "ocpkg-review-" (fun directory ->
      let* () = Sys_util.Result_list.iter (copy ~root ~directory)
        (String.split_on_char '\000' entries) in
      if not (Sys.file_exists (Filename.concat directory "ocpkg.mod")) then
        Error "revision contains no ocpkg.mod at the workspace path"
      else inspect directory)
end

module Finding = Proof_check.Finding

(* Compare a verdict per symbol, separately for target-independent checks
   and for each integer width. Source spans, solver witnesses and cache hits
   describe the verdict but are not part of its identity. *)
module Proof = struct
  type domain = Needs | Resource | Values of int

  let domain bits (f : Finding.t) = match f.kind with
    | "needs" -> Needs | "resource" -> Resource | _ -> Values bits

  let bits = function Needs | Resource -> None | Values n -> Some n

  let relative root (loc : Location.t) =
    let prefix = Filename.concat root "" in
    let position (p : Lexing.position) =
      let file = p.pos_fname and n = String.length prefix in
      if String.starts_with ~prefix file then
        {p with pos_fname = String.sub file n (String.length file - n)}
      else p
    in
    {loc with loc_start=position loc.loc_start; loc_end=position loc.loc_end}

  let priority (f : Finding.t) = match f.status with
    | "proved" -> 0
    | "conditional" -> 1
    | "blocked" -> 2
    | "counterexample" | "conflict" -> 4
    | _ -> 3

  let identity (f : Finding.t) =
    if f.status = "proved" then "proved", "", [], [], "", None
    else if f.status = "conditional" then f.status, "", [], f.assumptions, "", None
    else
      (* Compare the failing predicate, independent of its position or a
         solver's choice of witness. A blocked reason may quote a model. *)
      let predicate = List.find_map (fun (c : Contracts.clause) ->
        let pos = c.loc.loc_start and here = f.loc.loc_start in
        if pos.pos_cnum = here.pos_cnum && Filename.basename pos.pos_fname = Filename.basename here.pos_fname
        then Some c.expr else None) (f.spec.requires @ f.spec.ensures) in
      f.status, f.kind, f.via, f.assumptions,
      (if f.status = "blocked" then "" else f.reason), predicate

  let compare a b =
    let rank = Int.compare (priority b) (priority a) in
    if rank <> 0 then rank else Stdlib.compare (identity a) (identity b)

  let collect ~root results =
    List.concat_map (fun (bits, checks) ->
      List.filter_map (fun (f : Finding.t) ->
        if f.status = "blocked" && f.via = [] then None
        else Some (domain bits f, {f with loc=relative root f.loc})) checks) results

  let notes facts =
    List.filter_map (function
      | _, { Finding.status="unknown"; reason; _ } -> Some reason
      | _ -> None) facts
end

type property = Api | Contract | Raises | Suspends | Capabilities | Verification of Proof.domain

let property_name = function
  | Api -> "api" | Contract -> "contract" | Raises -> "raises"
  | Suspends -> "suspends" | Capabilities -> "capabilities" | Verification _ -> "verification"

module Facts = Map.Make (struct
  type t = string * string * property
  let compare = Stdlib.compare
end)

type fact = Text of string | Checks of Finding.t list

let describe = function
  | Text s -> s
  | Checks (f :: _) -> f.status
  | Checks [] -> assert false

let surface (index, proofs) =
  let describe = function None -> "unknown" | Some true -> "may" | Some false -> "no" in
  let add map (d : Semantic_index.declaration) =
    let put property value = Facts.add (d.symbol, d.kind, property) (Text value) in
    let map = put Api d.signature map in
    if d.kind <> "value" then map else
    let map = match Semantic_index.contract index d.symbol with
      | None -> map
      | Some contract -> put Contract contract map in
    let map = match Semantic_index.capabilities index d.symbol with
      | None -> map
      | Some caps -> put Capabilities (Capability_analysis.format_summary caps) map in
    match Semantic_index.effects index d.symbol with
    | None -> map
    | Some {raises; suspends} ->
        map |> put Raises (describe raises) |> put Suspends (describe suspends)
  in
  let declarations = List.fold_left add Facts.empty (Semantic_index.declarations index) in
  List.fold_left (fun facts (domain, (f : Finding.t)) ->
    Facts.update (f.symbol, "value", Verification domain) (function
      | None -> Some (Checks [f])
      | Some (Checks fs) -> Some (Checks (f :: fs))
      | Some (Text _) -> assert false) facts) declarations proofs
  |> Facts.map (function Checks fs -> Checks (List.sort_uniq Proof.compare fs) | text -> text)

type change = {
  symbol : string;
  namespace : string;
  property : property;
  before : string option;
  after : string option;
  evidence : (string * Finding.t) option;
  via : string list;
  impact : Semantic_index.impact;
}

let capability_vias baseline current symbol =
  let open Capability_analysis in
  let old_caps = match Semantic_index.capabilities baseline symbol with
    | Some s -> List.map fst s.capabilities
    | None -> []
  in
  match Semantic_index.capabilities current symbol with
  | None -> []
  | Some s ->
      let cap_paths =
        let added = List.filter (fun (c, _) -> not (List.mem c old_caps)) s.capabilities in
        let chosen = if added <> [] then added else s.capabilities in
        List.filter_map (fun (_, p) -> if p = [] then None else Some (format_path p)) chosen
      in
      let unk_paths =
        List.map (fun (u : unknown_edge) ->
          if u.path = [] then u.reason else u.reason ^ " via " ^ format_path u.path) s.unknowns
      in
      List.sort_uniq String.compare (cap_paths @ unk_paths)

let changes ((old_index, _) as baseline) ((new_index, _) as current) =
  let difference _ before after =
    match before, after with
    | Some (Checks xs), Some (Checks ys) when List.equal (fun x y -> Proof.compare x y = 0) xs ys -> None
    | Some (Text x), Some (Text y) when x = y -> None
    | _ -> Some (before, after)
  in
  let combine xs ys = List.sort_uniq String.compare (xs @ ys) in
  let impacts = Hashtbl.create 16 in
  let impact symbol =
    let old = Semantic_index.impact old_index symbol and fresh = Semantic_index.impact new_index symbol in
    Semantic_index.{callers = combine old.callers fresh.callers; tests = combine old.tests fresh.tests}
  in
  let evidence before after =
    let checks = function Some (Checks fs) -> fs | _ -> [] in
    let first xs ys = List.find_opt (fun f ->
      not (List.exists (fun g -> Proof.compare f g = 0) ys)) xs in
    let xs = checks before and ys = checks after in
    match first xs ys, first ys xs with
    | Some x, Some y when Proof.priority x > Proof.priority y -> Some ("before", x)
    | _, Some y -> Some ("after", y)
    | Some x, None -> Some ("before", x)
    | None, None -> None
  in
  Facts.merge difference (surface baseline) (surface current)
  |> Facts.bindings
  |> List.map (fun ((symbol, namespace, property), (before, after)) ->
       let evidence = evidence before after in
       let via = match property, evidence with
         | Capabilities, _ -> capability_vias old_index new_index symbol
         | Verification _, Some (_, f) -> f.via
         | _ -> []
       in
       {symbol; namespace; property; before=Option.map describe before;
        after=Option.map describe after; via; evidence;
        impact = Sys_util.memoized impacts symbol (fun () -> impact symbol)})

let details d =
  match d.property, d.evidence with
  | Verification domain, Some (side, f) ->
      let width = Option.fold ~none:"" ~some:(Printf.sprintf " %d-bit") (Proof.bits domain) in
      let values = List.map (fun (k, v) -> k ^ "=" ^ v) f.inputs in
      let detail = String.concat " " (List.filter ((<>) "") (f.reason :: values)) in
      let detail = if detail = "" then "" else " " ^ side ^ " " ^ detail in
      "verification" ^ width ^ " " ^ f.kind, detail, Some f.loc
  | _ -> property_name d.property, "", None

let compact_of_change (d : change) =
  let b = Option.value ~default:"none" d.before in
  let a = Option.value ~default:"none" d.after in
  let name, detail, location = details d in
  { Semantic_summary.symbol = d.symbol;
    fact = Printf.sprintf "%s: %s -> %s%s" name b a detail;
    status = "changed";
    location;
    path = List.nth_opt d.via 0;
    caller_count = List.length d.impact.callers;
    test_count = List.length d.impact.tests }

let proof_json d =
  let open Tool_json in
  match d.property, d.evidence with
  | Verification domain, Some (side, f) ->
      ["int_bits", Option.fold ~none:"null" ~some:int (Proof.bits domain);
       "side", string side; "obligation", string f.kind; "location", location f.loc;
       "inputs", object_ (List.map (fun (k,v) -> k, string v) f.inputs);
       "assumptions", list string f.assumptions; "reason", string f.reason]
  | _ -> []

let render ~compact ~json ~revision ~notes changes =
  if json then
    let open Tool_json in
    let optional = Option.fold ~none:"null" ~some:string in
    let change d =
      object_ (["symbol", string d.symbol; "namespace", string d.namespace; "kind", string (property_name d.property);
                "before", optional d.before; "after", optional d.after;
                "via", list string d.via;
                "callers", list string d.impact.callers; "tests", list string d.impact.tests;
                "summary", Semantic_summary.to_json (compact_of_change d)] @ proof_json d)
    in
    object_ ["revision", string revision; "changes", list change changes;
             "verification_notes", list string notes]
  else
    let change d =
      if compact then Semantic_summary.format_compact (compact_of_change d) else
      let line sign = Option.fold ~none:[] ~some:(fun text -> [sign ^ text]) in
      let section title = function [] -> [] | xs -> [title ^ String.concat ", " xs] in
      let name, detail, location = details d in
      let evidence = Option.fold ~none:[] ~some:(fun loc ->
        ["  " ^ Semantic_summary.format_loc loc ^ detail]) location in
      String.concat "\n" ([d.symbol ^ " (" ^ name ^ ")"] @
        line "- " d.before @ line "+ " d.after @ evidence @
        section "  via: " d.via @
        section "  callers: " d.impact.callers @ section "  tests: " d.impact.tests)
    in
    let lines = match changes with
      | [] -> ["No semantic changes detected"]
      | _ -> List.map change changes in
    String.concat (if compact then "\n" else "\n\n")
      (lines @ List.map (fun note -> "Verification unknown: " ^ note) notes)

let run ~root ~revision ~compact ~json ~inspect =
  let snapshot root =
    let+ index, results = inspect root in
    index, Proof.collect ~root:(Sys_util.realpath_or_self root) results
  in
  Sys_util.io_result (fun () ->
    let* current = snapshot root in
    let+ baseline = Snapshot.inspect ~root ~revision snapshot
      |> Result.map_error (fun message -> "reviewing " ^ revision ^ ": " ^ message) in
    let notes = List.sort_uniq String.compare
        (Proof.notes (snd baseline) @ Proof.notes (snd current)) in
    render ~compact ~json ~revision ~notes (changes baseline current))
