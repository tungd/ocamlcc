open Result.Syntax
open Typedtree
module IR = Proof_ir

let reject loc reason = raise (IR.Unsupported (loc, reason))

let rec has_sort ty sort =
  match Types.get_desc ty, sort with
  | Types.Tpoly (body, []), _ -> has_sort body sort
  | Types.Tconstr (path, [], _), Contracts.Int -> Path.same path Predef.path_int
  | Tconstr (path, [], _), Bool -> Path.same path Predef.path_bool
  | Tconstr (path, [t], _), Array s -> Path.same path Predef.path_array && has_sort t s
  | Tconstr (path, [t], _), Option s -> Path.same path Predef.path_option && has_sort t s
  | _ -> false

let bind env pat v =
  match pat.pat_desc with
  | Tpat_var (id, _, _) -> Ident.Map.add id v env
  | Tpat_any -> env
  | _ -> reject pat.pat_loc "pattern binding"

let is_option ty = match Types.get_desc ty with
  | Tconstr (path, [_], _) -> Path.same path Predef.path_option
  | _ -> false

let rec evaluate t env guard e =
  let loc = e.exp_loc in
  let eval = evaluate t env guard in
  match e.exp_desc with
  | Texp_ident (Path.Pident id, _, _) ->
      (match Ident.Map.find_opt id env with
       | Some value -> value
       | None -> reject loc ("unmodeled value " ^ Ident.name id))
  | Texp_constant (Const_int n) -> IR.integer t loc n
  | Texp_construct (_, c, []) when has_sort e.exp_type Bool ->
      IR.bool (c.cstr_name = "true")
  | Texp_construct (_, c, args) when is_option e.exp_type ->
      (match c.cstr_name, args with
       | "None", [] -> IR.optional None
       | "Some", [v] -> IR.optional (Some (eval v))
       | _ -> reject loc "unknown option constructor")
  | Texp_match (subject, cases, [], Total) ->
      let cases = List.map (fun case ->
        match split_pattern case.c_lhs with
        | Some pat, None -> {case with c_lhs=pat}
        | _ -> reject loc "exception pattern") cases in
      match_cases t env guard (eval subject) cases
  | Texp_let (Nonrecursive, [binding], body) ->
      let value = eval binding.vb_expr in
      evaluate t (bind env binding.vb_pat value) guard body
  | Texp_ifthenelse (condition, yes, Some no) ->
      let test = eval condition in
      let arm truth = evaluate t env (IR.branch t guard test truth) in
      let yes = arm true yes in
      IR.merge t loc test yes (arm false no)
  | Texp_apply ({exp_desc=Texp_ident (_, _, {val_kind=Val_prim p; _}); _}, args) ->
      let name = p.prim_name in
      let args = List.map (function
        | Asttypes.Nolabel, Arg arg -> arg
        | _ -> reject loc "labeled or partial application") args in
      let values = match name, args with
        | ("%sequand" | "%sequor"), [left; right] ->
            let left = eval left in
            [left; evaluate t env (IR.branch t guard left (name = "%sequand")) right]
        | _ -> List.map eval args in
      IR.primitive t loc guard name values
  | Texp_apply _ -> reject loc "call without a modeled primitive"
  | _ -> reject loc "expression outside the pure verification fragment"

and match_cases t env guard subject = function
  | [] -> reject Location.none "empty match"
  | case :: rest ->
      let pat = case.c_lhs in
      let loc = pat.pat_loc in
      if case.c_guard <> None then reject loc "guarded case";
      let test, bindings = match pat.pat_desc with
        | Tpat_var _ | Tpat_any -> IR.bool true, bind env pat subject
        | Tpat_construct (_, c, [], _) when has_sort pat.pat_type Bool ->
            IR.primitive t loc guard "%equal" [subject; IR.bool (c.cstr_name = "true")], env
        | Tpat_construct (_, c, args, _) when is_option pat.pat_type ->
            let present, payload = IR.option_parts loc subject in
            (match c.cstr_name, args, payload with
             | "Some", [p], Some v -> present, bind env p v
             | "None", [], _ -> IR.primitive t loc guard "%boolnot" [present], env
             | _ -> reject loc "unsupported option pattern")
        | Tpat_constant (Const_int n) ->
            IR.primitive t loc guard "%equal" [subject; IR.integer t loc n], env
        | _ -> reject loc "unsupported pattern" in
      (* The frontend proved exhaustiveness. Each preceding pattern has
         failed on the path to the final arm. *)
      if rest = [] then evaluate t bindings guard case.c_rhs
      else
        let selected = evaluate t bindings (IR.branch t guard test true) case.c_rhs in
        IR.merge t loc test selected (match_cases t env (IR.branch t guard test false) subject rest)

(* A local tail-recursive loop has a single entry, a test, a recursive
   edge and an exit. Prove the assertion once at entry and independently
   for arbitrary inductive states. Strict signed growth of the first
   parameter in a finite domain precludes an infinite sequence of calls. *)
let loop t outer binding initial =
  let id = match binding.vb_pat.pat_desc with
    | Tpat_var (id, _, _) -> id
    | _ -> reject binding.vb_loc "expected a loop name" in
  let params, invariant, test, step, exit = match binding.vb_expr.exp_desc with
    | Texp_function (params, Tfunction_body {exp_desc=Texp_sequence
        ({exp_desc=Texp_assert (invariant, _); _},
         {exp_desc=Texp_ifthenelse (test, step, Some exit); _}); _}) ->
        params, invariant, test, step, exit
    | _ -> reject binding.vb_loc "expected a loop invariant followed by if ... then loop ... else ..." in
  let variables = List.map (fun param ->
    match param.fp_arg_label, param.fp_kind with
    | Nolabel, Tparam_pat ({pat_desc=Tpat_var (_, name, _); _} as pat)
      when has_sort pat.pat_type Int -> pat, name.txt
    | _ -> reject param.fp_loc "expected integer loop variables") params in
  let bind_all values =
    List.fold_left2 (fun env (pat, _) v -> bind env pat v) outer variables values in
  let call env guard expr =
    match expr.exp_desc with
    | Texp_apply ({exp_desc=Texp_ident (Path.Pident f, _, _); _}, args)
      when Ident.same id f && List.length args = List.length variables ->
        List.map (function
          | Asttypes.Nolabel, Arg arg -> evaluate t env guard arg
          | _ -> reject expr.exp_loc "expected a full loop application") args
    | _ -> reject expr.exp_loc "expected a direct tail call to the loop" in
  let entry = IR.path t in
  let start = call outer entry initial in
  IR.prove t invariant.exp_loc "invariant initial" entry
    (evaluate t (bind_all start) entry invariant);
  let arbitrary = List.mapi (fun i (_, name) ->
    IR.arbitrary_int t (Printf.sprintf "loop.%d.%s" i name)) variables in
  let env = bind_all arbitrary in
  let inv = evaluate t env entry invariant in
  IR.restrict t inv true;
  let condition = evaluate t env (IR.path t) test in
  let taken = IR.branch t (IR.path t) condition true in
  let next = call env taken step in
  IR.prove t invariant.exp_loc "invariant step" taken
    (evaluate t (bind_all next) taken invariant);
  IR.prove t step.exp_loc "progress" taken
    (IR.primitive t step.exp_loc taken "%lessthan" [List.hd arbitrary; List.hd next]);
  IR.restrict t condition false;
  evaluate t env (IR.path t) exit

let rec body_value t env e =
  let guard = IR.path t in
  match e.exp_desc with
  | Texp_sequence ({exp_desc=Texp_assert (lemma, _); _}, rest) ->
      let claim = evaluate t env guard lemma in
      IR.prove t lemma.exp_loc "lemma" guard claim;
      IR.restrict t claim true;
      body_value t env rest
  | Texp_let (Nonrecursive, [binding], body) ->
      let value = evaluate t env guard binding.vb_expr in
      body_value t (bind env binding.vb_pat value) body
  | Texp_let (Recursive, [binding], initial) -> loop t env binding initial
  | _ -> evaluate t env guard e

(* The public interface can specialize a polymorphic implementation,
   including an identity function or an option payload. Check the resolved
   signature so a locally shadowed type cannot masquerade as a builtin. *)
let check_signature (spec : Contracts.t) signature =
  let rec matches args ty =
    match args, Types.get_desc ty with
    | [], _ -> has_sort ty spec.returns
    | (_, sort) :: rest, Tarrow (Nolabel, arg, result, _) ->
        has_sort arg sort && matches rest result
    | _ -> false in
  if not (List.exists (function
    | Types.Sig_value (id, v, Exported) when Ident.name id = spec.name ->
        matches spec.args v.val_type
    | _ -> false) signature)
  then reject spec.loc "contract and resolved public type disagree"

let lower bits (spec : Contracts.t) (impl : implementation) =
  let exported = List.find_map (function
    | Types.Sig_value (id, _, Exported) when Ident.name id = spec.name -> Some id
    | _ -> None) impl.structure.str_type in
  let binding = List.find_map (fun item ->
    match item.str_desc with
    | Tstr_value (Nonrecursive, bindings) ->
        List.find_map (fun vb ->
          match vb.vb_pat.pat_desc, exported with
          | Tpat_var (id, _, _), Some export when Ident.same id export -> Some vb.vb_expr
          | _ -> None) bindings
    | _ -> None) impl.structure.str_items in
  match binding with
  | Some {exp_desc=Texp_function (params, body); _} ->
      let t = IR.create ~bits spec in
      let rec apply env params values = match params, values with
        | {fp_arg_label=Nolabel; fp_kind=Tparam_pat pat; _} :: rest, v :: vs ->
            apply (bind env pat v) rest vs
        | [], _ ->
            (match body, values with
             | Tfunction_body e, [] -> body_value t env e
             | Tfunction_cases {partial=Total; cases; _}, [v] ->
                 match_cases t env (IR.path t) v cases
             | _ -> reject spec.loc "expected a fully applied exhaustive function")
        | _ -> reject spec.loc "parameter outside verification fragment" in
      let checks = IR.finish t (apply Ident.Map.empty params (IR.arguments t)) in
      if checks = [] then reject spec.loc "contract generates no obligations";
      checks
  | _ -> reject spec.loc "expected a direct nonrecursive function binding"

type options = {
  json : bool;
  bits : int;
  timeout_ms : int;
  export : string option;
  symbol : string option;
}

let rec options o = function
  | [] -> Ok o
  | "--json" :: rest -> options {o with json=true} rest
  | "--target" :: ("native" | "embedded" as target) :: rest ->
      options {o with bits=(if target = "native" then 63 else 31)} rest
  | "--export" :: path :: rest -> options {o with export=Some path} rest
  | "--timeout-ms" :: n :: rest ->
      (match int_of_string_opt n with
       | Some n when n > 0 -> options {o with timeout_ms=n} rest
       | _ -> Error "expected a positive timeout in milliseconds")
  | arg :: rest when not (String.starts_with ~prefix:"-" arg) && o.symbol = None ->
      options {o with symbol=Some arg} rest
  | _ -> Error "expected prove [Module.function] [--target native|embedded] [--timeout-ms N] [--export DIR] [--json]"

let collect workspace opts =
  let specs = Hashtbl.create 8 and work = ref [] in
  let caps = Capability_analysis.create () in
  let interface ~modname (sg : Typedtree.signature) =
    let filename = !Location.input_name in
    match Contracts.parse ~filename (Sys_util.read_file filename) with
    | Error reason -> Location.raise_errorf "%s" reason
    | Ok contracts ->
        List.iter (fun (spec : Contracts.t) ->
          let symbol = modname ^ "." ^ spec.name in
          if opts.symbol = None || opts.symbol = Some symbol then begin
            let has_value_clauses = spec.requires <> [] || spec.ensures <> [] in
            let value_work = ref (
              if has_value_clauses then Some (Error (spec.loc, "missing implementation"))
              else None)
            in
            work := (symbol, spec, value_work) :: !work;
            if has_value_clauses then
              try
                check_signature spec sg.sig_type;
                Hashtbl.add specs modname (spec, value_work)
              with IR.Unsupported (loc, reason) -> value_work := Some (Error (loc, reason))
          end) contracts in
  let implementation ~modname impl =
    Capability_analysis.add_implementation caps ~modname impl.structure impl.signature;
    List.iter (fun (spec, value_work) ->
      value_work := Some (try Ok (lower opts.bits spec impl)
        with IR.Unsupported (loc, reason) -> Error (loc, reason))) (Hashtbl.find_all specs modname) in
  let* () = Workspace.inspect workspace ~interface ~implementation () in
  if !work = [] then Error "no matching interface contracts"
  else Ok (List.rev !work, Capability_analysis.solve caps)

let run workspace args =
  let* opts = options {json=false; bits=63; timeout_ms=10000; export=None; symbol=None} args in
  let* work, cap_results = collect workspace opts in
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
  let verify (symbol, (spec : Contracts.t), value_work) =
    let report (loc : Location.t) kind status cached inputs ?(via = []) ?(forbidden = []) ?(unknowns = []) reason =
      if status <> "proved" then failed := true;
      let result = if opts.json then
        Tool_json.(object_ [
          "symbol", string symbol; "kind", string kind; "status", string status;
          "location", location loc; "int_bits", int opts.bits; "cached", string_of_bool cached;
          "contract", string (Contracts.canonical spec); "reason", string reason;
          "via", list string via; "forbidden", list string forbidden; "unknowns", list string unknowns;
          "inputs", object_ (List.map (fun (k,v) -> k,string v) inputs)])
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
         match Capability_analysis.find cap_results symbol with
         | None ->
             report loc "needs" "unsupported" false [] "missing implementation"
         | Some { capabilities; unknowns } ->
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
               report loc "needs" "conflict" false [] ~via ~forbidden:forbidden_names ~unknowns:unk_strs reason
             else if unknowns <> [] then
               report loc "needs" "unknown" false [] ~unknowns:unk_strs (String.concat "; " unk_strs)
             else
               report loc "needs" "proved" false [] "");
    match !value_work with
    | None -> Ok ()
    | Some (Error (loc, reason)) -> report loc "implementation" "unsupported" false [] reason; Ok ()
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
  let results = List.rev !results in
  print_endline (if opts.json then Tool_json.(object_ ["obligations",list Fun.id results])
    else String.concat "\n" results);
  if !failed then Error "unresolved proof obligations" else Ok ()
