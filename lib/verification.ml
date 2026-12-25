open Result.Syntax
module Finding = Proof_check.Finding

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

let format opts (f : Finding.t) =
  let { Finding.symbol; spec; loc; kind; status; cached; inputs; via; forbidden;
        unknowns; assumptions; reason } = f in
  let summary =
    { Semantic_summary.symbol;
      fact = (if reason <> "" then reason else kind ^ ": " ^ Contracts.canonical spec);
      status;
      location = Some loc;
      path = (match via with p :: _ -> Some p | [] -> None);
      caller_count = 0;
      test_count = 0 }
  in
  if opts.json then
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
    let detail = Finding.detail f in
    Printf.sprintf "%s:%d:%d %s %s (%d-bit) %s%s%s"
      pos.pos_fname pos.pos_lnum (pos.pos_cnum - pos.pos_bol) symbol kind opts.bits status
      (if cached then " (cached)" else "")
      (if detail = "" then "" else " " ^ detail)

let run workspace args =
  let started = Unix.gettimeofday () in
  let* opts = options {json=false; compact=false; bits=63; timeout_ms=Proof_solver.default_timeout_ms; export=None; symbol=None} args in
  let check = Proof_check.create ?symbol:opts.symbol ~bits:opts.bits () in
  let imports = ref Library_contracts.empty in
  let on_contracts store =
    imports := store;
    Library_contracts.import store check
  in
  let interface ~modname _ =
    let filename = !Location.input_name in
    match Contracts.parse ~filename (Sys_util.read_file filename) with
    | Error reason -> Location.raise_errorf "%s" reason
    | Ok specs -> Proof_check.declare check ~modname specs
  in
  let* () = Workspace.inspect workspace ~on_contracts ~interface
      ~implementation:(Proof_check.implementation ~streaming:true check) () in
  if not (Proof_check.has_work check) then Error "no matching interface contracts"
  else
    let* cache = Summary_cache.create ~root:workspace.root in
    let solver () = Proof_solver.create ~root:workspace.root ~timeout_ms:opts.timeout_ms ~export:opts.export in
    let findings = Proof_check.verify ~cache:(cache, imports_digest !imports) ~solver check in
    let results = List.map (format opts) findings in
    let reused = List.length (List.filter (fun (f : Finding.t) -> f.cached) findings) in
    let computed = List.length (List.filter (fun (f : Finding.t) ->
      not f.cached && f.status <> "blocked" && f.kind <> "implementation" && f.kind <> "writes")
      findings) in
    let elapsed_ms = int_of_float ((Unix.gettimeofday () -. started) *. 1000.0) in
    let stats = Tool_json.(object_ [
      "reused", int reused; "computed", int computed; "elapsed_ms", int elapsed_ms]) in
    print_endline (if opts.json then Tool_json.(object_ [
      "obligations", list Fun.id results; "summary_stats", stats])
      else String.concat "\n" results);
    if List.for_all Finding.resolved findings then Ok ()
    else Error "unresolved proof obligations"
