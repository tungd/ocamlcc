open Tool_json

let diagnostic (r : Location.report) =
  let severity, code = match r.kind with
    | Report_error -> "error", "error"
    | Report_warning id | Report_alert id -> "warning", id
    | Report_warning_as_error id | Report_alert_as_error id -> "error", id in
  let code = List.hd (String.split_on_char ' ' code) in
  let fields (m : Location.msg) =
    ["location", location m.loc;
     "message", string (Format.asprintf "%a" Format_doc.Doc.format m.txt)] in
  object_ (["severity", string severity; "code", string code;
            "related", list (fun m -> object_ (fields m)) r.sub] @ fields r.main)

let run ~json f =
  if not json then f () else
  let items = ref [] and failed = ref false in
  let record (r : Location.report) =
    (match r.kind with
     | Report_error | Report_warning_as_error _ | Report_alert_as_error _ -> failed := true
     | _ -> ());
    items := diagnostic r :: !items
  in
  let printer () =
    let base = Location.batch_mode_printer in
    {base with pp = fun _ _ r -> record r}
  in
  let result = Misc.protect_refs [Misc.R (Location.report_printer, printer)] f in
  (match result with Error text when not !failed -> record (Location.error text) | _ -> ());
  print_endline (object_ ["diagnostics", list Fun.id (List.rev !items)]);
  if !failed then Error "check failed" else result
