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

type property = Api | Contract | Raises | Suspends | Capabilities

let property_name = function
  | Api -> "api" | Contract -> "contract" | Raises -> "raises"
  | Suspends -> "suspends" | Capabilities -> "capabilities"

module Facts = Map.Make (struct
  type t = string * string * property
  let compare = Stdlib.compare
end)

let surface index =
  let describe = function None -> "unknown" | Some true -> "may" | Some false -> "no" in
  let add map (d : Semantic_index.declaration) =
    let put property value = Facts.add (d.symbol, d.kind, property) value in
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
  List.fold_left add Facts.empty (Semantic_index.declarations index)

type change = {
  symbol : string;
  namespace : string;
  property : property;
  before : string option;
  after : string option;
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

let changes baseline current =
  let difference _ before after =
    if before = after then None else Some (before, after) in
  let combine xs ys = List.sort_uniq String.compare (xs @ ys) in
  let impacts = Hashtbl.create 16 in
  let impact symbol =
    let old = Semantic_index.impact baseline symbol and fresh = Semantic_index.impact current symbol in
    Semantic_index.{callers = combine old.callers fresh.callers; tests = combine old.tests fresh.tests}
  in
  Facts.merge difference (surface baseline) (surface current)
  |> Facts.bindings
  |> List.map (fun ((symbol, namespace, property), (before, after)) ->
       let via = match property with
         | Capabilities -> capability_vias baseline current symbol
         | Api | Contract | Raises | Suspends -> []
       in
       {symbol; namespace; property; before; after; via;
        impact = Sys_util.memoized impacts symbol (fun () -> impact symbol)})

let compact_of_change (d : change) =
  let b = Option.value ~default:"none" d.before in
  let a = Option.value ~default:"none" d.after in
  { Semantic_summary.symbol = d.symbol;
    fact = Printf.sprintf "%s: %s -> %s" (property_name d.property) b a;
    status = "changed";
    location = None;
    path = (match d.via with p :: _ -> Some p | [] -> None);
    caller_count = List.length d.impact.callers;
    test_count = List.length d.impact.tests }

let render ?(compact = false) ~json ~revision changes =
  if json then
    let open Tool_json in
    let optional = Option.fold ~none:"null" ~some:string in
    let change d =
      object_ ["symbol", string d.symbol; "namespace", string d.namespace; "kind", string (property_name d.property);
               "before", optional d.before; "after", optional d.after;
               "via", list string d.via;
               "callers", list string d.impact.callers; "tests", list string d.impact.tests;
               "summary", Semantic_summary.to_json (compact_of_change d)]
    in
    object_ ["revision", string revision; "changes", list change changes]
  else if compact then
    match changes with
    | [] -> "No semantic changes detected"
    | changes ->
        String.concat "\n" (List.map (fun d -> Semantic_summary.format_compact (compact_of_change d)) changes)
  else
    let change d =
      let line sign = Option.fold ~none:[] ~some:(fun text -> [sign ^ text]) in
      let section title = function [] -> [] | xs -> [title ^ String.concat ", " xs] in
      String.concat "\n" ([d.symbol ^ " (" ^ property_name d.property ^ ")"] @
        line "- " d.before @ line "+ " d.after @
        section "  via: " d.via @
        section "  callers: " d.impact.callers @ section "  tests: " d.impact.tests)
    in
    match changes with
    | [] -> "No semantic changes detected"
    | changes -> String.concat "\n\n" (List.map change changes)

let run ~root ~revision ~compact ~json ~inspect =
  Sys_util.io_result (fun () ->
    let* current = inspect root in
    let+ baseline = Snapshot.inspect ~root ~revision inspect
      |> Result.map_error (fun message -> "reviewing " ^ revision ^ ": " ^ message) in
    render ~compact ~json ~revision (changes baseline current))
