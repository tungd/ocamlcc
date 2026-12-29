open Typedtree
module IR = Proof_ir

let reject loc reason = raise (IR.Unsupported (loc, reason))

let rec has_sort ty sort =
  match Types.get_desc ty, sort with
  | Types.Tpoly (body, []), _ -> has_sort body sort
  | Types.Tconstr (path, [], _), Contracts.Int -> Path.same path Predef.path_int
  | Tconstr (path, [], _), Bool -> Path.same path Predef.path_bool
  | Tconstr (path, [], _), Unit -> Path.same path Predef.path_unit
  | Tconstr (path, [t], _), Array s -> Path.same path Predef.path_array && has_sort t s
  | Tconstr (path, [t], _), Option s -> Path.same path Predef.path_option && has_sort t s
  | _ -> false

let bind env pat v =
  match pat.pat_desc with
  | Tpat_var (id, _, _) -> Ident.Map.add id v env
  | Tpat_any -> env
  | Tpat_construct (_, c, [], _) when c.cstr_name = "()" && has_sort pat.pat_type Unit -> env
  | _ -> reject pat.pat_loc "pattern binding"

let is_option ty = match Types.get_desc ty with
  | Tconstr (path, [_], _) -> Path.same path Predef.path_option
  | _ -> false

type context = {
  ir : IR.t;
  resolve : Path.t -> (string * Contracts.t) option;
}

let stores_array e =
  let found = ref false in
  let expr sub e =
    (match e.exp_desc with
     | Texp_ident (_, _, {val_kind=Val_prim {prim_name="%array_safe_set"; _}; _}) -> found := true
     | _ -> ());
    Tast_iterator.default_iterator.expr sub e in
  let iterator = {Tast_iterator.default_iterator with expr} in
  iterator.expr iterator e;
  !found

let positional loc args =
  List.map (function
    | Asttypes.Nolabel, Arg e -> e
    | _ -> reject loc "labeled or partial application") args

let arguments loc eval args =
  (* OCaml does not specify sibling evaluation order. Do not prove an
     application using a value that could precede or follow a store. *)
  (match args with
   | _ :: _ :: _ when List.exists stores_array args ->
       reject loc "array mutation in unordered call arguments"
   | _ -> ());
  List.map eval args

let rec evaluate ({ir=t; resolve} as ctx) env guard e =
  let loc = e.exp_loc in
  let eval = evaluate ctx env guard in
  match e.exp_desc with
  | Texp_ident (Path.Pident id, _, _) ->
      (match Ident.Map.find_opt id env with
       | Some value -> value
       | None -> reject loc ("unmodeled value " ^ Ident.name id))
  | Texp_constant (Const_int n) -> IR.integer t loc n
  | Texp_construct (_, c, []) when has_sort e.exp_type Bool ->
      IR.bool (c.cstr_name = "true")
  | Texp_construct (_, c, []) when has_sort e.exp_type Unit && c.cstr_name = "()" ->
      IR.unit_val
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
      match_cases ctx env guard (eval subject) cases
  | Texp_let (Nonrecursive, [binding], body) ->
      let value = eval binding.vb_expr in
      evaluate ctx (bind env binding.vb_pat value) guard body
  | Texp_ifthenelse (condition, yes, Some no) ->
      let test = eval condition in
      let arm truth = evaluate ctx env (IR.branch t guard test truth) in
      let yes = arm true yes in
      IR.merge t loc test yes (arm false no)
  | Texp_ifthenelse (condition, yes, None) when has_sort e.exp_type Unit ->
      let test = eval condition in
      ignore (evaluate ctx env (IR.branch t guard test true) yes);
      IR.unit_val
  | Texp_sequence (first, rest) ->
      ignore (eval first);
      eval rest
  | Texp_apply (({exp_desc=Texp_ident (path, _, vd); _} as fn), args) ->
      let args = positional loc args in
      let path = Env.normalize_value_path None fn.exp_env path in
      (match vd.val_kind, args with
       | Val_prim {prim_name=("%sequand" | "%sequor") as name; _}, [left; right] ->
           let left = eval left in
           let right = evaluate ctx env (IR.branch t guard left (name = "%sequand")) right in
           IR.primitive t loc guard name [left; right]
       | _ ->
           let values = arguments loc eval args in
           match resolve path, vd.val_kind with
           | Some (symbol, spec), _ when spec.ensures <> [] || spec.requires <> [] ->
               IR.call t loc guard symbol spec values
           | _, Val_prim p -> IR.primitive t loc guard p.prim_name values
           | _ -> reject loc ("no value contract for " ^ Path.name path))
  | Texp_apply _ -> reject loc "indirect application"
  | _ -> reject loc "expression outside the pure verification fragment"

and match_cases ({ir=t; _} as ctx) env guard subject = function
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
      if rest = [] then evaluate ctx bindings guard case.c_rhs
      else
        let selected = evaluate ctx bindings (IR.branch t guard test true) case.c_rhs in
        IR.merge t loc test selected (match_cases ctx env (IR.branch t guard test false) subject rest)

let loop ({ir=t; _} as ctx) outer binding initial =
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
        arguments expr.exp_loc (evaluate ctx env guard) (positional expr.exp_loc args)
    | _ -> reject expr.exp_loc "expected a direct tail call to the loop" in
  let entry = IR.path t in
  let start = call outer entry initial in
  IR.prove t invariant.exp_loc "invariant initial" entry
    (evaluate ctx (bind_all start) entry invariant);
  (* The loop head stands for every iteration, so only the invariant may
     describe an array that a step writes. *)
  if stores_array binding.vb_expr then IR.forget_writes t;
  let arbitrary = List.mapi (fun i (_, name) ->
    IR.arbitrary_int t (Printf.sprintf "loop.%d.%s" i name)) variables in
  let env = bind_all arbitrary in
  let inv = evaluate ctx env entry invariant in
  IR.restrict t inv true;
  let condition = evaluate ctx env (IR.path t) test in
  let taken = IR.branch t (IR.path t) condition true in
  let next = call env taken step in
  IR.prove t invariant.exp_loc "invariant step" taken
    (evaluate ctx (bind_all next) taken invariant);
  IR.prove t step.exp_loc "progress" taken
    (IR.primitive t step.exp_loc taken "%lessthan" [List.hd arbitrary; List.hd next]);
  IR.restrict t condition false;
  evaluate ctx env (IR.path t) exit

let rec body_value ({ir=t; _} as ctx) env e =
  let guard = IR.path t in
  match e.exp_desc with
  | Texp_sequence ({exp_desc=Texp_assert (lemma, _); _}, rest) ->
      let claim = evaluate ctx env guard lemma in
      IR.prove t lemma.exp_loc "lemma" guard claim;
      IR.restrict t claim true;
      body_value ctx env rest
  | Texp_sequence (first, rest) ->
      ignore (evaluate ctx env guard first);
      body_value ctx env rest
  | Texp_let (Nonrecursive, [binding], body) ->
      let value = evaluate ctx env guard binding.vb_expr in
      body_value ctx (bind env binding.vb_pat value) body
  | Texp_let (Recursive, [binding], initial) -> loop ctx env binding initial
  | _ -> evaluate ctx env guard e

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

let exported (impl : implementation) id =
  List.exists (function
    | Types.Sig_value (other, _, Exported) -> Ident.same id other
    | _ -> false) impl.structure.str_type

let resolver ~modname ~lookup (impl : implementation) path =
  (* A local Pident is a candidate only when it is the exact exported
     binding. A nested module or a shadowing let cannot inherit its spec. *)
  match Path.flatten path with
  | `Ok (id, []) when exported impl id ->
      lookup (modname ^ "." ^ Ident.name id)
  | `Ok (id, parts) when Ident.persistent id ->
      lookup (String.concat "." (Ident.name id :: parts))
  | _ -> None

let expression ~resolve t (spec : Contracts.t) e =
  let ctx = {ir=t; resolve} in
  let rec apply env params body values = match params, values with
    | {fp_arg_label=Nolabel; fp_kind=Tparam_pat pat; _} :: rest, v :: vs ->
        apply (bind env pat v) rest body vs
    | [], _ ->
        (match body, values with
         | Tfunction_body e, [] -> body_value ctx env e
         | Tfunction_cases {partial=Total; cases; _}, [v] ->
             match_cases ctx env (IR.path t) v cases
         | _ -> reject spec.loc "expected a fully applied exhaustive function")
    | _ -> reject spec.loc "parameter outside verification fragment" in
  match e.exp_desc with
    | Texp_function (params, body) -> apply Ident.Map.empty params body (IR.arguments t)
    | Texp_assert (condition, _) -> evaluate ctx Ident.Map.empty (IR.path t) condition
    | _ -> body_value ctx Ident.Map.empty e

let lower ?(resolve = fun _ -> None) bits (spec : Contracts.t) (impl : implementation) =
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
  | Some ({exp_desc=Texp_function _; _} as e) ->
      let ir = IR.create ~bits spec in
      let checks = IR.finish ir (expression ~resolve ir spec e) in
      if checks = [] && spec.writes = None then reject spec.loc "contract generates no obligations";
      checks
  | _ -> reject spec.loc "expected a direct nonrecursive function binding"

type body = (IR.step list, Location.t * string) result

let checked ~resolve bits spec (impl : implementation) =
  try
    check_signature spec impl.signature;
    Ok (lower ~resolve bits spec impl)
  with IR.Unsupported (loc, reason) -> Error (loc, reason)

(* A caller needs no interface of its own. Try the whole pure body first,
   retaining only the prefix needed for the last call requirement. *)
type caller = { spec : Contracts.t; checks : body; approximation : string option }

type application = {
  symbol : string;
  contract : Contracts.t;
  actuals : expression list;
  location : Location.t;
  guards : (expression * bool) list;
}

let required_calls ~resolve bindings expression =
  let found = ref [] and guards = ref [] in
  let expr sub e =
    let walk = Tast_iterator.default_iterator.expr sub in
    match e.exp_desc with
    | Texp_apply (({exp_desc=Texp_ident (path, _, _); _} as fn), args) ->
        (match resolve (Env.normalize_value_path None fn.exp_env path) with
         | Some (symbol, (contract : Contracts.t))
           when contract.requires <> [] && List.length args = List.length contract.args &&
                List.for_all (function Asttypes.Nolabel, Arg _ -> true | _ -> false) args ->
             found := {symbol; contract; actuals=positional e.exp_loc args;
                       location=e.exp_loc; guards= !guards} :: !found
         | _ -> ());
        walk e
    | Texp_ifthenelse (condition, yes, no) ->
        sub.expr sub condition;
        let outer = !guards in
        let branch truth e =
          guards := (condition, truth) :: outer;
          sub.expr sub e;
          guards := outer in
        branch true yes;
        Option.iter (branch false) no
    | Texp_let (Nonrecursive, vbs, _) ->
        List.iter (fun vb -> match vb.vb_pat.pat_desc with
          | Tpat_var (id, _, _) -> bindings := Ident.Map.add id vb.vb_expr !bindings
          | _ -> ()) vbs;
        walk e
    | _ -> walk e
  in
  let iter = {Tast_iterator.default_iterator with expr} in
  iter.expr iter expression;
  List.rev !found

let parameter i p =
  let pat = match p.fp_kind with
    | Tparam_pat pat -> pat
    | _ -> reject p.fp_loc "optional parameter" in
  let name = match pat.pat_desc with
    | Tpat_var (_, name, _) -> name.txt
    | _ -> "arg" ^ string_of_int i in
  let sorts = Contracts.[Int; Bool; Unit; Option Int; Option Bool; Array Int; Array Bool] in
  match List.find_opt (has_sort pat.pat_type) sorts with
  | Some sort -> name, sort
  | None -> reject pat.pat_loc "parameter outside verification fragment"

let caller_prefix ~resolve ~bits spec e calls =
  let args = match e.exp_desc with
    | Texp_function (params, _) -> List.mapi parameter params
    | _ -> [] in
  let spec = {spec with Contracts.args} in
  let ir = IR.create ~bits spec in
  (try ignore (expression ~resolve ir spec e) with
   | IR.Unsupported _ as exn ->
       (* A suffix like printing the result cannot invalidate earlier checks.
          Account for every required application, including nested calls. *)
       let completed = List.filter_map (function
         | IR.Use {symbol; loc; spec} when spec.requires <> [] -> Some (symbol, loc)
         | _ -> None) (IR.steps ir) in
       let expected = List.map (fun call -> call.symbol, call.location) calls in
       if List.sort compare expected <> List.sort compare completed then raise exn);
  let rec prefix = function
    | IR.Check {callee=Some _; _} :: _ as xs -> List.rev xs
    | _ :: xs -> prefix xs
    | [] -> reject spec.loc "unmodeled application"
  in
  {spec; checks=Ok (prefix (List.rev (IR.steps ir))); approximation=None}

(* A call inside I/O or an unmodeled loop may only require an immutable
   scalar fact. Quantify over all other arguments. A proof then applies
   regardless of surrounding code, but a model may be unreachable. Never
   use this approximation for guarantees, mutations or concrete witnesses. *)
let local_requirements ~bits bindings (spec : Contracts.t) why call =
  let loc = call.location in
  let spec = {spec with loc} in
  let reason = "cannot check requirements of " ^ call.symbol ^ ": " ^ why in
  let checks =
    try
      let ir = IR.create ~bits {spec with args=call.contract.args} in
      let primitive name args = IR.primitive ir loc (IR.path ir) name args in
      let rec origin e = match e.exp_desc with
        | Texp_ident (Path.Pident id, _, _) ->
            (match Ident.Map.find_opt id bindings with Some rhs -> origin rhs | None -> e)
        | _ -> e in
      let rec constant e = match e.exp_desc with
        | Texp_constant (Const_int n) -> Some (IR.integer ir loc n)
        | Texp_apply ({exp_desc=Texp_ident (_, _, {val_kind=Val_prim p; _}); _},
                      [_, Arg a; _, Arg b])
          when List.mem p.prim_name ["%addint"; "%subint"; "%mulint"] ->
            (match constant a, constant b with
             | Some a, Some b -> Some (primitive p.prim_name [a; b])
             | _ -> None)
        | _ -> None in
      let env = ref Ident.Map.empty in
      let actual arg value =
        let rhs = origin arg in
        let value = match rhs.exp_desc with
          | Texp_apply ({exp_desc=Texp_ident (_, _, {val_kind=Val_prim p; _}); _}, [_, Arg _])
            when List.mem p.prim_name ["%bytes_length"; "%string_length"; "%array_length"] ->
              IR.restrict ir (primitive "%lessequal" [IR.integer ir loc 0; value]) true;
              value
          | _ -> Option.value ~default:value (constant rhs) in
        (match arg.exp_desc with
         | Texp_ident (Path.Pident id, _, _) when has_sort arg.exp_type Int ->
             env := Ident.Map.add id value !env
         | _ -> ());
        value in
      let args = List.map2 actual call.actuals (IR.arguments ir) in
      let operand e = match e.exp_desc with
        | Texp_ident (Path.Pident id, _, _) when Ident.Map.mem id !env ->
            Ident.Map.find_opt id !env
        | _ -> constant (origin e) in
      let rec restrict truth guard =
        match guard.exp_desc with
        | Texp_apply ({exp_desc=Texp_ident (_, _, {val_kind=Val_prim p; _}); _},
                      [_, Arg a; _, Arg b]) ->
            (match p.prim_name with
             | "%sequand" when truth -> restrict true a; restrict true b
             | "%sequor" when not truth -> restrict false a; restrict false b
             | "%lessequal" | "%lessthan" | "%greaterequal" | "%greaterthan"
             | "%equal" | "%notequal" ->
                 (match operand a, operand b with
                  | Some x, Some y -> IR.restrict ir (primitive p.prim_name [x; y]) truth
                  | _ -> ())
             | _ -> ())
        | _ -> () in
      List.iter (fun (guard, truth) -> restrict truth guard) call.guards;
      IR.preconditions ir loc call.symbol call.contract args;
      Ok (IR.steps ir)
    with IR.Unsupported (_, why) -> Error (loc, reason ^ " (" ^ why ^ ")")
  in
  {spec; checks; approximation=Some reason}

let call_sites ~resolve ~skip ~bits (impl : implementation) =
  let count = ref 0 and globals = ref Ident.Map.empty in
  let anonymous () = incr count; Printf.sprintf "<init#%d>" !count in
  let check ~public name e =
    if skip ~public name then [] else
    let bindings = ref !globals in
    match required_calls ~resolve bindings e with
    | [] -> []
    | first :: _ as calls ->
        let spec = Contracts.{name; args=[]; returns=Other; result="_"; loc=first.location;
          needs=None; writes=None; opens=None; borrows=None; closes=None;
          requires=[]; ensures=[]} in
        try [caller_prefix ~resolve ~bits spec e calls] with
        | IR.Unsupported (_, why) -> List.map (local_requirements ~bits !bindings spec why) calls
  in
  let rec visit prefix tree =
    List.concat_map (fun item -> match item.str_desc with
      | Tstr_value (rec_flag, bindings) ->
          List.concat_map (fun vb -> match vb.vb_pat.pat_desc with
            | Tpat_var (id, name, _) ->
                if rec_flag = Nonrecursive then globals := Ident.Map.add id vb.vb_expr !globals;
                check ~public:(prefix = "" && exported impl id) (prefix ^ name.txt) vb.vb_expr
            | _ -> check ~public:false (prefix ^ anonymous ()) vb.vb_expr) bindings
      | Tstr_eval (e, _) -> check ~public:false (prefix ^ anonymous ()) e
      | Tstr_module {mb_name={txt=Some name; _}; mb_expr; _} ->
          visit_module (prefix ^ name ^ ".") mb_expr
      | _ -> []) tree.str_items
  and visit_module prefix m =
    match m.mod_desc with
    | Tmod_structure tree -> visit prefix tree
    | Tmod_constraint (inner, _, _, _) -> visit_module prefix inner
    | _ -> []
  in
  visit "" impl.structure
