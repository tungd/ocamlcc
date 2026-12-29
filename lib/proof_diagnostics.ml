open Result.Syntax

module Mode = struct
  type t = Off | Warn | Error

  let parse = function
    | "warn" -> Ok Warn
    | "error" -> Ok Error
    | "off" -> Ok Off
    | _ -> Result.Error "expected --verification warn|error|off"
end

type t = {
  mode : Mode.t;
  bits : int;
  imports : Proof_check.t -> (unit, string) result;
  solver : unit -> (Proof_solver.t, string) result;
}

let create ?(imports = fun _ -> Ok ()) ~mode ~bits ~solver () =
  { mode; bits; imports; solver }

(* Comments are erased by PPX and absent from CMIs. Avoid a second parse
   in ordinary interfaces, but let the OCaml lexer decide what is a comment. *)
let rec marker s i =
  match String.index_from_opt s i '@' with
  | None -> false
  | Some j -> (j >= 2 && s.[j-2] = '(' && s.[j-1] = '*') || marker s (j+1)

let may_have_requirements text =
  let rec search i =
    match String.index_from_opt text i 'r' with
    | None -> false
    | Some j -> j + 8 <= String.length text &&
        (String.sub text j 8 = "requires" || search (j+1))
  in
  marker text 0 && search 0

let with_diagnostics mode action =
  let failed = ref false in
  let emit loc message =
    let kind =
      if mode = Mode.Error then begin
        failed := true;
        Location.Report_warning_as_error "verification"
      end else Location.Report_warning "verification"
    in
    Location.print_report Format.err_formatter { (Location.error ~loc message) with kind }
  in
  let* value = action emit in
  if !failed then Error "unresolved verification diagnostics" else Ok value

let read_interface emit ~filename path =
  let source = Sys_util.read_file path in
  if not (marker source 0) then [] else
  let specs, errors = Contracts.collect ~filename source in
  List.iter (fun (loc, reason) -> emit loc ("Invalid contract: " ^ reason)) errors;
  specs

let check_interface mode path =
  if mode = Mode.Off then Ok () else
  with_diagnostics mode (fun emit ->
    ignore (read_interface emit ~filename:path path);
    Ok ())

let run config ~source_path ~interfaces visit =
  match config with
  | None | Some { mode = Off; _ } -> visit None
  | Some { mode; bits; imports; solver } ->
      with_diagnostics mode (fun emit ->
        let check = Proof_check.create ~bits () in
        List.iter (fun (modname, path) ->
          let specs = read_interface emit ~filename:(source_path path) path in
          Proof_check.declare check ~modname specs) interfaces;
        (match imports check with
         | Ok () -> ()
         | Error msg -> emit Location.none ("Cannot verify dependency contracts: " ^ msg));
        if not (Proof_check.has_work check || Proof_check.checks_callers check) then
          visit None
        else begin
          let+ value = visit (Some check) in
          List.iter (fun (f : Proof_check.Finding.t) ->
            (* A dependency's own report can be outside this workspace.
               Surface the failed import once, then skip dependent checks. *)
            if f.status <> "proved" &&
               (f.status <> "blocked" || (f.kind = "call" && f.via <> [])) then
              let detail = Proof_check.Finding.detail f in
              emit f.loc (Printf.sprintf "%s %s (%d-bit) %s%s" f.symbol f.kind bits
                f.status (if detail = "" then "" else ": " ^ detail)))
            (Proof_check.verify ~solver check);
          value
        end)

let verify_units config ~source_path ~implementation ~request steps =
  let interfaces = List.filter_map (fun (step : Dep_graph.Step.t) ->
    match step.kind with
    | `Mli -> Some ((request step : Pipeline.Request.t).modname, step.path)
    | `Ml -> None) steps in
  run config ~source_path ~interfaces (function
    | None -> Ok ()
    | Some check ->
        (* Parallel workers and unit-cache hits do not return typed trees.
           Reuse their CMIs and prepared sources, without duplicating the
           frontend warnings already emitted during compilation. *)
        let visit (step : Dep_graph.Step.t) =
          match step.kind with
          | `Mli -> Ok ()
          | `Ml ->
              let r = request step in
              if not (Proof_check.needs_body check ~modname:r.modname) then Ok () else
              let* ast = implementation step.path in
              let source = match ast with None -> Sys_util.read_file step.path | Some _ -> "" in
              Frontend.with_implementation ?ast ~include_dirs:r.include_dirs
                ~hidden_include_dirs:r.hidden_include_dirs ?output_prefix:r.output_prefix
                ?interface_cmi:r.interface_cmi
                ~nopervasives:r.nopervasives ~nostdlib:r.nostdlib ~no_alias_deps:r.no_alias_deps
                ~nolabels:r.nolabels ~open_modules:r.open_modules ~source_file:step.path
                ~filename:r.filename ~modname:r.modname source
                (fun _ -> Proof_check.implementation check ~modname:r.modname)
              |> Result.map_error (fun e -> e.Frontend.msg)
        in
        let silent _ _ = None in
        Misc.protect_refs Misc.[R (Location.warning_reporter, silent);
                                R (Location.alert_reporter, silent)]
          (fun () -> Sys_util.Result_list.iter visit steps))
