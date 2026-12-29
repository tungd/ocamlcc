open Typedtree

type role = Opens | Borrows | Closes

type signature = {
  opens_result : bool;
  param_roles : (int * role) list;
}

type result = {
  status : string;
  reason : string;
  paths : string list;
  assumptions : string list;
}

type handle_kind = Owned | Borrowed_param | Must_close_param

type handle_meta = {
  id : int;
  label : string;
  kind : handle_kind;
}

type hstate = Open | Closed | Maybe_open

module IntMap = Map.Make (Int)

type state = hstate IntMap.t

type env_entry =
  | Val of aval
  | Thunk of {
      captured : env_entry Ident.Map.t;
      params : function_param list;
      body : function_body;
      free : int list;
      self : Ident.t option;
    }
  | Loop of state * int list

and aval =
  | Handles of int list  (* one handle on every returning path *)
  | Tuple of aval list
  | Possible_handles of int list  (* conditional aliases or closure captures *)
  | Unknown

type unit_fn = {
  canonical : string;
  params : function_param list;
  body : function_body;
  contract : signature option;
}

type source = Builtin | Local | Imported of string * result

type t = {
  sigs : (string, signature * source) Hashtbl.t;
  reports : (string, result * string list) Hashtbl.t;
}

let proved = {status="proved"; reason=""; paths=[]; assumptions=[]}

let conditional assumptions =
  let assumptions = List.sort_uniq String.compare assumptions in
  if assumptions = [] then proved
  else {proved with status="conditional"; assumptions;
                    reason="assuming " ^ String.concat "; " assumptions}

let unsupported reason = {proved with status="unsupported"; reason}

let conflict paths =
  {proved with status="conflict"; reason=String.concat "; " paths; paths}

let normalize_stdlib unit_name =
  let prefix = "Stdlib__" in
  if String.starts_with ~prefix unit_name then
    let len = String.length prefix in
    String.sub unit_name len (String.length unit_name - len)
  else unit_name

let signature_of_contract (spec : Contracts.t) =
  if spec.opens = None && spec.borrows = None && spec.closes = None then None
  else
    let opens_result =
      match spec.opens with
      | Some o -> List.mem spec.result o.names
      | None -> false
    in
    let closes_names = match spec.closes with Some c -> c.names | None -> [] in
    let borrows_names = match spec.borrows with Some b -> b.names | None -> [] in
    let param_roles =
      List.mapi (fun i (name, _) ->
        if List.mem name closes_names then Some (i, Closes)
        else if List.mem name borrows_names then Some (i, Borrows)
        else None) spec.args
      |> List.filter_map Fun.id
    in
    Some { opens_result; param_roles }

let opens = { opens_result = true; param_roles = [] }
let borrows = { opens_result = false; param_roles = [0, Borrows] }
let closes = { opens_result = false; param_roles = [0, Closes] }

let primitive_signature name =
  match Ccalls.handle name with
  | Some Opens -> Some opens
  | Some Borrows -> Some borrows
  | Some Closes -> Some closes
  | Some (Checked_fd _ | Checked_pointer _) | None -> None

let seed_builtins sigs =
  let add names s = List.iter (fun n -> Hashtbl.replace sigs n (s, Builtin)) names in
  add [
    "Stdlib.open_in"; "Stdlib.open_in_bin"; "Stdlib.open_out"; "Stdlib.open_out_bin";
  ] opens;
  add [
    "Stdlib.input_char"; "Stdlib.input_byte"; "Stdlib.input_line"; "Stdlib.input";
    "Stdlib.really_input"; "Stdlib.output_string"; "Stdlib.output_char";
    "Stdlib.output_bytes"; "Stdlib.output"; "Stdlib.flush";
    "Stdlib.seek_in"; "Stdlib.seek_out"; "Stdlib.pos_in"; "Stdlib.pos_out";
    "Stdlib.in_channel_length"; "Stdlib.out_channel_length";
  ] borrows;
  add [
    "Stdlib.close_in"; "Stdlib.close_in_noerr"; "Stdlib.close_out"; "Stdlib.close_out_noerr";
  ] closes

let create () =
  let sigs = Hashtbl.create 64 in
  seed_builtins sigs;
  { sigs; reports = Hashtbl.create 32 }

let add_signature t ~canonical s = Hashtbl.replace t.sigs canonical (s, Local)

let add_import t ~canonical ~cmi ~proof signature =
  match Hashtbl.find_opt t.sigs canonical with
  | Some (_, Local) -> ()
  | _ -> Hashtbl.replace t.sigs canonical (signature, Imported (cmi, proof))

let add_contract t ~modname (spec : Contracts.t) =
  Option.iter (fun s -> add_signature t ~canonical:(modname ^ "." ^ spec.name) s)
    (signature_of_contract spec)

let join_hstate a b =
  match a, b with
  | Open, Open -> Open
  | Closed, Closed -> Closed
  | _ -> Maybe_open

let join_state a b =
  IntMap.merge (fun _ x y ->
    match x, y with
    | Some a, Some b -> Some (join_hstate a b)
    | Some a, None | None, Some a -> Some a
    | None, None -> None) a b

let join_opt_state a b =
  match a, b with
  | None, x | x, None -> x
  | Some sa, Some sb -> Some (join_state sa sb)

let rec handles_in_aval = function
  | Handles hs | Possible_handles hs -> hs
  | Tuple items -> List.concat_map handles_in_aval items
  | Unknown -> []

let rec uncertain = function
  | Possible_handles (_ :: _) -> true
  | Tuple items -> List.exists uncertain items
  | _ -> false

let rec join_aval left right a b =
  (* A choice of two fresh descriptors can be returned or closed. A
     choice between two descriptors already live on both paths cannot
     discharge both obligations. Keep possible aliases for escape checks. *)
  let accounts_for st hs h = List.mem h hs || not (IntMap.mem h st) in
  let union xs ys = List.sort_uniq Int.compare (xs @ ys) in
  match a, b with
  | Handles xs, Handles ys
    when List.for_all (accounts_for left xs) ys && List.for_all (accounts_for right ys) xs ->
      Handles (union xs ys)
  | Tuple xs, Tuple ys when List.length xs = List.length ys ->
      Tuple (List.map2 (join_aval left right) xs ys)
  | _ ->
      match union (handles_in_aval a) (handles_in_aval b) with
      | [] -> Unknown
      | hs -> Possible_handles hs

let join_branches (n1, ex1, v1) (n2, ex2, v2) =
  (* Raising does not contribute a result. A returning scalar does. *)
  let value = match n1, n2 with
    | None, _ -> v2
    | _, None -> v1
    | Some left, Some right -> join_aval left right v1 v2
  in
  join_opt_state n1 n2, join_opt_state ex1 ex2, value

let checked_opener = function
  | Some (Ccalls.Checked_fd _ | Checked_pointer _) -> true
  | _ -> false

let primitive = function
  | {exp_desc=Texp_ident (_, _, {val_kind=Val_prim p; _}); _} -> Some p.prim_name
  | _ -> None

(* Check the sentinel, identity and arity together. Zero is a valid Unix
   descriptor, whereas a null native pointer cannot convey ownership. *)
let checks_open_status id open_fn args guard =
  match Option.bind (primitive open_fn) Ccalls.handle, guard.exp_desc with
  | Some role, Texp_apply (test, [_, Arg {exp_desc=Texp_ident (Path.Pident tested, _, _); _};
                                 _, Arg {exp_desc=Texp_constant zero; _}]) ->
      Ident.same id tested && List.for_all (function _, Arg _ -> true | _ -> false) args &&
      (match role, primitive test, zero with
       | Checked_fd n, Some "%lessthan", Const_int 0
       | Checked_pointer n, Some "%equal", Const_nativeint 0n -> n = List.length args
       | _ -> false)
  | _ -> false

(* A successful checked constructor can return its handle in a record.
   Establish the exact typed field, with no arbitrary computation between
   acquiring and returning it. Other records still count as escapes. *)
let pointer_field id ~tracked = function
  | {exp_desc=Texp_record {fields; extended_expression=None; _}; _} ->
      let assigned = ref [] in
      let simple = Array.for_all (function
        | label, Overridden (_, {exp_desc=Texp_ident (Path.Pident value, _, _); _}) ->
            if Ident.same id value then begin
              assigned := label.Data_types.lbl_uid :: !assigned; true
            end else not (tracked value)
        | _, Overridden (_, {exp_desc=Texp_constant _; _}) -> true
        | _ -> false) fields in
      (match simple, !assigned with true, [uid] -> Some uid | _ -> None)
  | _ -> None

let analyze_fn t names helpers fields (fn : unit_fn) =
  let inferred_fields = ref [] in
  let pointer label = Types.Uid.Set.mem label.Data_types.lbl_uid !fields in
  let uses = ref [] in
  let next_hid = ref 0 in
  let metas : (int, handle_meta) Hashtbl.t = Hashtbl.create 8 in
  let touched = ref (Option.is_some fn.contract) in
  let errors = ref [] in
  let add_error msg =
    if not (List.mem msg !errors) then errors := msg :: !errors
  in
  let fresh_handle label kind =
    touched := true;
    let id = !next_hid in
    incr next_hid;
    Hashtbl.replace metas id { id; label; kind };
    id
  in
  let label_of id =
    match Hashtbl.find_opt metas id with
    | Some m -> m.label
    | None -> Printf.sprintf "#%d" id
  in
  let kind_of id =
    match Hashtbl.find_opt metas id with
    | Some m -> m.kind
    | None -> Owned
  in
  let rec bind_pattern env pat v =
    match pat.pat_desc with
    | Tpat_var (id, _, _) -> Ident.Map.add id (Val v) env
    | Tpat_alias (inner, id, _, _, _) -> bind_pattern (Ident.Map.add id (Val v) env) inner v
    | Tpat_any -> env
    | Tpat_tuple ps ->
        let pats = List.map snd ps in
        let vs = match v with
          | Tuple xs when List.length xs = List.length pats -> xs
          | _ -> List.map (fun _ -> Unknown) pats
        in
        List.fold_left2 bind_pattern env pats vs
    | Tpat_construct (_, { cstr_name = "Some"; _ }, [p], _) ->
        let inner = match v with Tuple [x] -> x | _ -> Unknown in
        bind_pattern env p inner
    | _ -> env
  in
  let lookup_val env id =
    match Ident.Map.find_opt id env with
    | Some (Val v) -> v
    | Some (Thunk {free; _} | Loop (_, free)) -> Possible_handles free
    | None -> Unknown
  in
  let captures env expression =
    let found = ref [] in
    let expr iter e =
      (match e.exp_desc with
       | Texp_ident (Path.Pident id, _, _) ->
           found := handles_in_aval (lookup_val env id) @ !found
       | _ -> ());
      Tast_iterator.default_iterator.expr iter e in
    let iter = {Tast_iterator.default_iterator with expr} in
    iter.expr iter expression;
    List.sort_uniq Int.compare !found
  in
  let lookup_sig fn_expr args =
    match fn_expr.exp_desc with
    | Texp_ident (path, _, vd) ->
        let path = Env.normalize_value_path None fn_expr.exp_env path in
        let prim = match vd.val_kind with Val_prim p -> Some p.prim_name | _ -> None in
        let name = match Path.flatten path with
          | `Ok (head, parts) when Ident.persistent head ->
              Some (String.concat "." (normalize_stdlib (Ident.name head) :: parts))
          | `Ok (id, []) -> Ident.Map.find_opt id names
          | _ -> None in
        let display = Option.value ~default:("<local>." ^ Path.name path) name in
        let signature = match Option.bind name (Hashtbl.find_opt t.sigs) with
          | Some (signature, Imported (cmi, _)) when Frontend.matches_cmi ~symbol:display cmi ->
              Some (signature, true)
          | Some (signature, Local) -> Some (signature, true)
          | Some (signature, Builtin) -> Some (signature, false)
          | _ -> Option.map (fun s -> s, false) (Option.bind prim primitive_signature)
        in
        let full = signature <> None && List.for_all (function _, Arg _ -> true | _ -> false) args &&
          List.length args = List.length (fst (Frontend.split_function_type fn_expr.exp_env vd.val_type)) in
        let roles = match signature with
          | Some (s, dependency) when full ->
              if dependency then uses := display :: !uses;
              Some s
          | _ -> None in
        display, prim, roles
    | _ -> "<expr>", None, None
  in
  let stdlib_member fn unit_name member =
    match fn.exp_desc with
    | Texp_ident (path, _, _) ->
        (match Path.flatten (Env.normalize_value_path None fn.exp_env path) with
         | `Ok (id, parts) when Ident.persistent id ->
             (Ident.name id = "Stdlib__" ^ unit_name && parts = [member]) ||
             (Ident.name id = "Stdlib" && parts = [unit_name; member])
         | _ -> false)
    | _ -> false
  in
  (* Option.iter consumes its callback synchronously. A partial borrow
     may be applied once or skipped. Either path preserves ownership. *)
  let iter_borrow fn args =
    match args with
    | [Asttypes.Nolabel, Arg {exp_desc=Texp_apply (callback, supplied); _}; Nolabel, Arg value]
      when stdlib_member fn "Option" "iter" ->
        let args = supplied @ [Asttypes.Nolabel, Arg value] in
        (match lookup_sig callback args with
         | _, _, Some {opens_result=false; param_roles}
           when List.for_all (fun (_, role) -> role = Borrows) param_roles ->
             Some (callback, args)
         | _ -> None)
    | _ -> None
  in
  let is_noerr_or_pure display prim =
    display = "Stdlib.close_in_noerr" || display = "Stdlib.close_out_noerr"
    || display = "close_in_noerr" || display = "close_out_noerr"
    || display = "Stdlib.ignore" || display = "ignore"
    || match prim with Some ("%ignore" | "%identity") -> true | _ -> false
  in
  let is_raise display prim =
    display = "Stdlib.raise" || display = "raise"
    || display = "Stdlib.raise_notrace" || display = "raise_notrace"
    || display = "Stdlib.failwith" || display = "failwith"
    || display = "Stdlib.invalid_arg" || display = "invalid_arg"
    || match prim with Some "%raise" -> true | _ -> false
  in
  let check_borrow st hid =
    touched := true;
    match IntMap.find_opt hid st with
    | Some Closed -> add_error ("use after close of resource " ^ label_of hid)
    | Some Maybe_open -> add_error ("possible use after close of resource " ^ label_of hid)
    | _ -> ()
  in
  let check_close st hid =
    touched := true;
    if kind_of hid = Borrowed_param then
      add_error ("cannot close borrowed resource " ^ label_of hid);
    match IntMap.find_opt hid st with
    | Some Closed ->
        add_error ("double close of resource " ^ label_of hid);
        st
    | Some Maybe_open ->
        add_error ("possible double close of resource " ^ label_of hid);
        IntMap.add hid Closed st
    | _ -> IntMap.add hid Closed st
  in
  let rec eval env st e =
    let loc_label () =
      let p = e.exp_loc.loc_start in
      Printf.sprintf "L%d" p.pos_lnum
    in
    let merge_step (n1, ex1, _) fn =
      match n1 with
      | None -> (None, ex1, Unknown)
      | Some s1 ->
          let (n2, ex2, v2) = fn s1 in
          (n2, join_opt_state ex1 ex2, v2)
    in
    match e.exp_desc with
    | Texp_ident (Path.Pident id, _, _) ->
        (Some st, None, lookup_val env id)
    | Texp_ident _ | Texp_constant _ ->
        (Some st, None, Unknown)
    | Texp_let (Nonrecursive,
        [{ vb_pat = { pat_desc = Tpat_var (id, name, _); _ } as pat;
           vb_expr = { exp_desc = Texp_apply (open_fn, args); _ };
           _ }],
        { exp_desc = Texp_ifthenelse (guard, failure, Some success); _ })
      when checks_open_status id open_fn args guard ->
        let opened = eval_apply ~checked_open:true ~hint:None env st open_fn args loc_label in
        merge_step opened (fun st ->
          let failed = eval (bind_pattern env pat Unknown) st failure in
          let h = fresh_handle name.txt Owned in
          let live = IntMap.add h Open st in
          let passed =
            let tracked id = handles_in_aval (lookup_val env id) <> [] in
            match Option.bind (primitive open_fn) Ccalls.handle, pointer_field id ~tracked success with
            | Some (Checked_pointer _), Some uid ->
                inferred_fields := uid :: !inferred_fields;
                (Some live, None, Handles [h])
            | _ -> eval (bind_pattern env pat (Handles [h])) live success in
          join_branches failed passed)
    | Texp_let (Nonrecursive, bindings, body) ->
        let rec step cur_env res = function
          | [] ->
              merge_step res (fun s -> eval cur_env s body)
          | vb :: rest ->
              match vb.vb_pat.pat_desc, vb.vb_expr.exp_desc with
              | Tpat_var (id, _, _), Texp_function (params, fbody) ->
                  let fn = Thunk {captured=cur_env; params; body=fbody; self=None;
                                  free=captures cur_env vb.vb_expr} in
                  let env' = Ident.Map.add id fn cur_env in
                  step env' res rest
              | _ ->
                  let res' =
                    merge_step res (fun s ->
                      let label_hint =
                        match vb.vb_pat.pat_desc with Tpat_var (_, nm, _) -> Some nm.txt | _ -> None
                      in
                      let (n, ex, v) = eval_with_label label_hint cur_env s vb.vb_expr in
                      (n, ex, v))
                  in
                  let v = match res' with (_, _, v) -> v in
                  let cur_env' = bind_pattern cur_env vb.vb_pat v in
                  step cur_env' res' rest
        in
        step env (Some st, None, Unknown) bindings
    | Texp_let (Recursive, bindings, body) ->
        let cur_env =
          List.fold_left (fun acc vb ->
            match vb.vb_pat.pat_desc, vb.vb_expr.exp_desc with
            | Tpat_var (id, _, _), Texp_function (params, fbody) ->
                let free = captures env vb.vb_expr in
                if free <> [] && List.length bindings > 1 then
                  add_error "mutually recursive closures capture a resource";
                Ident.Map.add id (Thunk {captured=env; params; body=fbody; free; self=Some id}) acc
            | _ ->
                if captures env vb.vb_expr <> [] then add_error "recursive value captures a resource";
                acc) env bindings
        in
        eval cur_env st body
    | Texp_sequence (first, second) ->
        let res1 = eval env st first in
        merge_step res1 (fun s -> eval env s second)
    | Texp_while (condition, body) ->
        merge_step (eval env st condition) (fun current ->
          if not (IntMap.equal (=) st current) then
            add_error "resource ownership changes in a loop condition";
          eval_loop env current body)
    | Texp_for (_, _, first, last, _, body) ->
        merge_step (eval env st first) (fun s ->
          merge_step (eval env s last) (fun s -> eval_loop env s body))
    | Texp_ifthenelse ({exp_desc=Texp_apply (test, [
          _, Arg {exp_desc=Texp_field ({exp_desc=Texp_ident (Path.Pident id, _, _); _}, _, field); _};
          _, Arg {exp_desc=Texp_constant (Const_nativeint 0n); _}]); _}, yes, no)
      when pointer field && List.mem (primitive test) [Some "%equal"; Some "%notequal"] &&
           handles_in_aval (lookup_val env id) <> [] ->
        (* A live resource has passed its constructor's non-null check. *)
        List.iter (check_borrow st) (handles_in_aval (lookup_val env id));
        if primitive test = Some "%notequal" then eval env st yes
        else (match no with Some e -> eval env st e | None -> Some st, None, Unknown)
    | Texp_ifthenelse (cond, yes, no_opt) ->
        merge_step (eval env st cond) (fun sc ->
          let taken = eval env sc yes in
          let other = match no_opt with
            | Some no -> eval env sc no
            | None -> (Some sc, None, Unknown)
          in
          join_branches taken other)
    | Texp_match (subj, cases, [], _) ->
        let ns, exs, vs = eval env st subj in
        let select which =
          List.filter_map (fun (case : computation case) ->
            Option.map (fun pat -> {case with c_lhs=pat}) (which (split_pattern case.c_lhs))) cases in
        let normal = match ns with
          | None -> None, None, Unknown
          | Some ss -> eval_cases env ss None vs (select fst) in
        eval_handlers env normal exs (select snd)
    | Texp_try (body, cases, _) ->
        let (n, ex, v) = eval env st body in
        eval_handlers env (n, None, v) ex cases
    | Texp_tuple es ->
        eval_list env st (List.map snd es) (fun vs -> Tuple vs)
    | Texp_construct (_, c, args) ->
        eval_list env st args (fun vs ->
          if c.cstr_name = "Some" then Tuple vs
          else begin
            List.iter (fun v ->
              List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via constructor " ^ c.cstr_name))
                (handles_in_aval v)) vs;
            Unknown
          end)
    | Texp_record { fields; extended_expression = None; _ } ->
        let exprs = Array.to_list fields |> List.filter_map (fun (_, ld) ->
          match ld with Overridden (_, e) -> Some e | Kept _ -> None)
        in
        eval_list env st exprs (fun vs ->
          List.iter (fun v ->
            List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via record/ref"))
              (handles_in_aval v)) vs;
          Unknown)
    | Texp_array (_, es) ->
        eval_list env st es (fun vs ->
          List.iter (fun v ->
            List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via array"))
              (handles_in_aval v)) vs;
          Unknown)
    | Texp_field (recv, _, field) ->
        let n, ex, v = eval env st recv in
        Option.iter (fun st -> List.iter (check_borrow st) (handles_in_aval v)) n;
        n, ex, (if pointer field then v else Unknown)
    | Texp_setfield (recv, _, field, value) ->
        let (n1, ex1, receiver) = eval env st recv in
        if pointer field then Option.iter (fun st ->
          List.iter (fun h ->
            match IntMap.find_opt h st, value.exp_desc with
            | Some Closed, Texp_constant (Const_nativeint 0n) -> ()
            | _ -> add_error ("overwrite of resource " ^ label_of h))
            (handles_in_aval receiver)) n1;
        merge_step (n1, ex1, Unknown) (fun s ->
          let (n2, ex2, v) = eval env s value in
          List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via mutable field"))
            (handles_in_aval v);
          (n2, ex2, Unknown))
    | Texp_function _ ->
        (* Constructing a closure does not run its body. Direct local calls
           and Fun.protect evaluate it in its captured environment below. *)
        let free = captures env e in
        List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via closure")) free;
        (Some st, None, Possible_handles free)
    | Texp_apply (fn_expr, raw_args) ->
        eval_apply ~hint:None env st fn_expr raw_args loc_label
    | _ ->
        (Some st, None, Unknown)

  and eval_with_label hint env st e =
    match e.exp_desc with
    | Texp_apply (fn_expr, raw_args) ->
        let loc_label () =
          match hint with Some h -> h | None -> Printf.sprintf "L%d" e.exp_loc.loc_start.pos_lnum
        in
        eval_apply ~hint env st fn_expr raw_args loc_label
    | _ -> eval env st e

  and eval_list env st exprs wrap =
    let rec loop cur_st ex_acc vals = function
      | [] -> (Some cur_st, ex_acc, wrap (List.rev vals))
      | e :: rest ->
          let (n, ex, v) = eval env cur_st e in
          let ex_acc' = join_opt_state ex_acc ex in
          match n with
          | None -> (None, ex_acc', Unknown)
          | Some s' -> loop s' ex_acc' (v :: vals) rest
    in
    loop st None [] exprs

  and eval_loop env st body =
    let n, raised, _ = eval env st body in
    (* The body may run zero or many times. Require the same live handles
       on its back edge. Fresh resources may be opened and closed inside. *)
    Option.iter (fun next ->
      IntMap.iter (fun h state ->
        match IntMap.find_opt h st with
        | Some old when state = old -> ()
        | None when state = Closed -> ()
        | _ -> add_error ("loop changes ownership of resource " ^ label_of h)) next) n;
    Some st, raised, Unknown

  and eval_handlers env normal raised (cases : value case list) =
    match raised with
    | None -> normal
    | Some s ->
        let catches_all = List.exists (fun case ->
          match case.c_lhs.pat_desc, case.c_guard with
          | (Tpat_var _ | Tpat_any), None -> true
          | _ -> false) cases in
        let uncaught = if catches_all then None else raised in
        join_branches normal (eval_cases env s uncaught Unknown cases)

  and eval_cases env st ex_in subj_val (cases : value case list) =
    List.fold_left (fun acc (case : value case) ->
      let cenv = bind_pattern env case.c_lhs subj_val in
      let branch = match case.c_guard with
        | None -> eval cenv st case.c_rhs
        | Some guard ->
            let n, ex, _ = eval cenv st guard in
            if (match n with Some s -> not (IntMap.equal (=) st s) | None -> false) then
              add_error "resource ownership changes in a match guard";
            (match n with
             | None -> None, ex, Unknown
             | Some s ->
                 let n, raised, v = eval cenv s case.c_rhs in
                 n, join_opt_state ex raised, v) in
      join_branches acc branch)
      (None, ex_in, Unknown) cases

  and run_local entry st args =
    match entry with
    | Loop (initial, _) ->
        if not (IntMap.equal (=) initial st) then
          add_error "resource ownership changes before recursive call";
        if List.exists (fun v -> handles_in_aval v <> []) args then
          add_error "recursive call passes a resource";
        Some st, Some st, Unknown
    | Thunk {captured; params; body; self; free}
      when List.length params = List.length args ->
        (* A recursive transfer loop may borrow captured handles. Check
           the state on its back edge and exit before using this summary. *)
        let env = match self with
          | None -> captured
          | Some id -> Ident.Map.add id (Loop (st, free)) captured in
        let env = List.fold_left2 (fun env param v ->
          match param.fp_kind with
          | Tparam_pat pat -> bind_pattern env pat v
          | Tparam_optional_default _ ->
              if handles_in_aval v <> [] then add_error "optional resource argument";
              env) env params args in
        let n, ex, v = match body with
          | Tfunction_body e -> eval env st e
          | Tfunction_cases {cases; _} -> eval_cases env st None Unknown cases in
        if self <> None then begin
          Option.iter (fun s -> if not (IntMap.equal (=) st s) then
            add_error "resource ownership changes in a recursive function") n;
          if handles_in_aval v <> [] then add_error "recursive function returns a resource"
        end;
        n, ex, v
    | _ ->
        add_error "unresolved local resource callback";
        Some st, Some st, Unknown

  and run_thunk env st arg_expr =
    match arg_expr.exp_desc with
    | Texp_function (_params, Tfunction_body body) ->
        eval env st body
    | Texp_ident (Path.Pident id, _, _) ->
        (match Ident.Map.find_opt id env with
         | Some (Thunk _ as fn) -> run_local fn st [Unknown]
         | _ ->
             add_error "unresolved Fun.protect callback";
             (Some st, Some st, Unknown))
    | _ ->
        add_error "unresolved Fun.protect callback";
        (Some st, Some st, Unknown)

  and eval_apply ?(checked_open=false) ~hint env st fn_expr raw_args loc_label =
    let display, prim, sig_opt = lookup_sig fn_expr raw_args in
    (match prim with
     | Some name when not checked_open && checked_opener (Ccalls.handle name) ->
         touched := true;
         add_error ("unchecked " ^ name ^ " result can leak a resource")
     | _ -> ());
    match iter_borrow fn_expr raw_args with
    | Some (callback, args) -> eval_apply ~hint env st callback args loc_label
    | None when stdlib_member fn_expr "Fun" "protect" -> begin
      let fin_opt = ref None and work_opt = ref None in
      List.iter (function
        | (Asttypes.Labelled "finally" | Optional "finally"), Arg e -> fin_opt := Some e
        | Nolabel, Arg e -> work_opt := Some e
        | _ -> ()) raw_args;
      match !fin_opt, !work_opt with
      | Some fin_expr, Some work_expr ->
          touched := true;
          let (nw, exw, vw) = run_thunk env st work_expr in
          let norm_after =
            match nw with
            | None -> (None, None)
            | Some sn ->
                let (nf, exf, _) = run_thunk env sn fin_expr in
                (nf, exf)
          in
          let ex_after =
            match exw with
            | None -> None
            | Some se ->
                let (nfe, exfe, _) = run_thunk env se fin_expr in
                join_opt_state nfe exfe
          in
          let final_ex = join_opt_state (snd norm_after) ex_after in
          (fst norm_after, final_ex, vw)
      | _ -> (Some st, Some st, Unknown)
    end
    | None -> begin
      let pos_args =
        List.filter_map (function (_, Arg e) -> Some e | _ -> None) raw_args
      in
      let (n, ex, arg_tuple) = eval_list env st pos_args (fun vs -> Tuple vs) in
      let arg_vals = match arg_tuple with Tuple vs -> vs | _ -> [] in
      match n with
      | None -> (None, ex, Unknown)
      | Some cur_st ->
          let local = match fn_expr.exp_desc with
            | Texp_ident (Path.Pident id, _, _) -> Ident.Map.find_opt id env
            | _ -> None in
          let helper = match fn_expr.exp_desc with
            | Texp_ident (Path.Pident id, _, _) when sig_opt = None &&
                List.exists (fun v -> handles_in_aval v <> []) arg_vals ->
                Ident.Map.find_opt id helpers
            | _ -> None in
          match local, helper with
          | Some ((Thunk _ | Loop _) as fn), _ ->
              let n, raised, v = run_local fn cur_st arg_vals in
              n, join_opt_state ex raised, v
          | _, Some (params, body) when List.length params = List.length arg_vals ->
              (* Earlier, direct, nonrecursive helpers can forward a handle
                 without exposing a new public contract. *)
              let env = List.fold_left2 bind_pattern Ident.Map.empty params arg_vals in
              let n, raised, v = eval env cur_st body in
              n, join_opt_state ex raised, v
          | _ ->
          if is_raise display prim then
            (None, join_opt_state ex (Some cur_st), Unknown)
          else if display = "ref" || display = "Stdlib.ref" || prim = Some "%makemutable" then begin
            List.iter (fun v ->
              List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via ref"))
                (handles_in_aval v)) arg_vals;
            (Some cur_st, ex, Unknown)
          end else if prim = Some "%array_safe_set" then begin
            List.iter (fun v ->
              List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via array"))
                (handles_in_aval v)) arg_vals;
            (Some cur_st, Some cur_st |> join_opt_state ex, Unknown)
          end else
            let next_st = ref cur_st in
            let closed_now = ref [] in
            let handle_role idx v =
              let hs = handles_in_aval v in
              let role_opt = match sig_opt with
                | Some s -> List.assoc_opt idx s.param_roles
                | None -> None
              in
              if role_opt = Some Closes && uncertain v then
                add_error ("cannot establish which resource is closed by " ^ display);
              List.iter (fun h ->
                match role_opt with
                | Some Borrows -> check_borrow !next_st h
                | Some Closes ->
                    closed_now := h :: !closed_now;
                    next_st := check_close !next_st h
                | Some Opens | None ->
                    if not (is_noerr_or_pure display prim) then
                      add_error (Printf.sprintf "resource %s escapes via call to %s" (label_of h) display)) hs
            in
            List.iteri handle_role arg_vals;
            (* A close call terminates ownership on normal return without
               marking the closed handle as Already-Closed in exception paths
               (preserving accurate try/with cleanup tracking). Other open
               handles remain live on exceptional exits. *)
            let ex_after =
              if is_noerr_or_pure display prim then ex
              else if !closed_now <> [] then
                let remaining =
                  List.fold_left (fun acc h -> IntMap.remove h acc) cur_st !closed_now
                in
                if IntMap.is_empty remaining then ex
                else join_opt_state ex (Some remaining)
              else join_opt_state ex (Some !next_st)
            in
            let ret_v =
              match sig_opt with
              | Some s when s.opens_result ->
                  let lbl = Option.value ~default:(loc_label ()) hint in
                  let hid = fresh_handle lbl Owned in
                  next_st := IntMap.add hid Open !next_st;
                  Handles [hid]
              | _ -> Unknown
            in
            (Some !next_st, ex_after, ret_v)
    end

  in

  (* Bind function parameters and initial resource states from contract. *)
  let init_env = ref Ident.Map.empty in
  let init_st = ref IntMap.empty in
  let param_roles = match fn.contract with Some c -> c.param_roles | None -> [] in
  let parameter idx label =
    match List.assoc_opt idx param_roles with
    | None -> Unknown
    | Some role ->
        let kind = match role with Closes -> Must_close_param | Borrows -> Borrowed_param | Opens -> Owned in
        let hid = fresh_handle label kind in
        init_st := IntMap.add hid Open !init_st;
        Handles [hid]
  in
  let argument idx = Printf.sprintf "arg%d" idx in
  List.iteri (fun idx param ->
    let pat = match param.fp_kind with
      | Tparam_pat pat | Tparam_optional_default (pat, _) -> pat in
    let label = match pat.pat_desc with Tpat_var (_, name, _) -> name.txt | _ -> argument idx in
    let v = parameter idx label in
    init_env := bind_pattern !init_env pat v) fn.params;

  let final_norm, final_ex, ret_val =
    match fn.body with
    | Tfunction_body body_expr -> eval !init_env !init_st body_expr
    | Tfunction_cases { cases; _ } ->
        (* [function ...] binds one additional argument in its cases. *)
        let idx = List.length fn.params in
        let v = parameter idx (argument idx) in
        eval_cases !init_env !init_st None v cases
  in
  let arity = List.length fn.params + (match fn.body with Tfunction_body _ -> 0 | Tfunction_cases _ -> 1) in
  if List.exists (fun (i, _) -> i >= arity) param_roles then
    add_error "resource role on a partially applied function";
  let opens_result = match fn.contract with Some c -> c.opens_result | None -> false in
  let returned_handles = handles_in_aval ret_val in
  if not opens_result then
    List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via return")) returned_handles
  else if returned_handles = [] || uncertain ret_val
          || List.exists (fun h -> kind_of h <> Owned) returned_handles then
    add_error "contract opens {result} but not every return provides an owned resource";

  (* Verify exit states for every tracked handle. *)
  for h = 0 to !next_hid - 1 do
    let lbl = label_of h in
    let k = kind_of h in
    let is_returned = List.mem h returned_handles in
    (match final_norm with
     | None -> ()
     | Some st_n ->
         (match k, IntMap.find_opt h st_n with
          | Owned, Some Open ->
              if not (opens_result && is_returned) then
                add_error ("unclosed resource " ^ lbl ^ " on normal exit")
          | Owned, Some Maybe_open ->
              add_error ("unclosed resource " ^ lbl ^ " on branch exit")
          | Owned, Some Closed when opens_result && is_returned ->
              add_error ("returned resource " ^ lbl ^ " was already closed")
          | Must_close_param, Some Open ->
              add_error ("parameter " ^ lbl ^ " declared in closes is not closed")
          | Must_close_param, Some Maybe_open ->
              add_error ("parameter " ^ lbl ^ " declared in closes may not be closed")
          | Borrowed_param, Some (Closed | Maybe_open) ->
              add_error ("borrowed resource " ^ lbl ^ " was closed")
          | _ -> ()));
    (match final_ex with
     | None -> ()
     | Some st_e ->
         (match k, IntMap.find_opt h st_e with
          | (Owned | Must_close_param), Some (Open | Maybe_open) ->
              add_error ("unclosed resource " ^ lbl ^ " on exceptional exit")
          | _ -> ()))
  done;

  if not !touched then None else
  let report = if !errors = [] then proved else conflict (List.rev !errors) in
  if report.status = "proved" && opens_result then
    List.iter (fun uid -> fields := Types.Uid.Set.add uid !fields) !inferred_fields;
  Some (report, List.sort_uniq String.compare !uses)

(* Resolve calls while the typed unit's load path is active. Keep small
   summaries and edges only, including for a filtered verification request. *)
let add_implementation t ~modname (structure : structure) (_sg : Types.signature) =
  let names = ref Ident.Map.empty and helpers = ref Ident.Map.empty in
  let fields = ref Types.Uid.Set.empty in
  let local canonical =
    match Hashtbl.find_opt t.sigs canonical with Some (s, Local) -> Some s | _ -> None in
  let rec visit prefix (tree : structure) =
    let exported id = List.exists (function
      | Types.Sig_value (other, _, Exported) -> Ident.same id other
      | _ -> false) tree.str_type in
    let register id =
      let canonical = prefix ^ "." ^ Ident.name id in
      names := Ident.Map.add id canonical !names;
      canonical
    in
    List.iter (fun item ->
      match item.str_desc with
      | Tstr_value (rec_flag, bindings) ->
          List.iter (fun vb ->
            match vb.vb_pat.pat_desc, vb.vb_expr.exp_desc with
            | Tpat_var (id, _, _), Texp_function (params, body) when exported id ->
                let canonical = register id in
                let fn = { canonical; params; body; contract=local canonical } in
                Option.iter (Hashtbl.replace t.reports canonical) (analyze_fn t !names !helpers fields fn);
                (match rec_flag, body, fn.contract with
                 | Nonrecursive, Tfunction_body e, None ->
                     let pats = List.filter_map (function
                       | {fp_kind=Tparam_pat pat; fp_arg_label=Nolabel; _} -> Some pat
                       | _ -> None) params in
                     if List.length pats = List.length params then
                       helpers := Ident.Map.add id (pats, e) !helpers
                 | _ -> ())
            | _ -> ()) bindings
      | Tstr_primitive {val_id=id; val_val={val_kind=Val_prim p; _}; _} when exported id ->
          let canonical = register id in
          Option.iter (fun declared ->
            let result = match primitive_signature p.prim_name with
              | Some role when role = declared -> proved
              | Some _ -> conflict ["contradictory resource role for " ^ p.prim_name]
              | None when String.starts_with ~prefix:"%" p.prim_name ||
                          checked_opener (Ccalls.handle p.prim_name) ->
                  unsupported ("unmodeled resource primitive " ^ p.prim_name)
              | None -> conditional [canonical ^ " -> native " ^ p.prim_name] in
            Hashtbl.replace t.reports canonical (result, [])) (local canonical)
      | Tstr_module { mb_name = { txt = Some name; _ }; mb_expr; _ } ->
          visit_mod (prefix ^ "." ^ name) mb_expr
      | _ -> ()) tree.str_items
  and visit_mod prefix m =
    match m.mod_desc with
    | Tmod_structure s -> visit prefix s
    | Tmod_constraint (inner, _, _, _) -> visit_mod prefix inner
    | _ -> ()
  in
  visit modname structure

let solve t =
  let solved = Hashtbl.create 32 in
  let rec resolve symbol =
    match Hashtbl.find_opt solved symbol with
    | Some verdict -> verdict
    | None ->
        match Hashtbl.find_opt t.reports symbol with
        | None ->
            (match Hashtbl.find_opt t.sigs symbol with
             | Some (_, Imported (_, proof)) -> proof
             | _ -> unsupported ("missing resource implementation for " ^ symbol))
        | Some (verdict, []) -> verdict
        | Some (verdict, deps) ->
            Hashtbl.add solved symbol (unsupported ("cyclic resource contracts at " ^ symbol));
            let merge acc callee =
              let next = resolve callee in
              let assumptions = List.sort_uniq String.compare (next.assumptions @ acc.assumptions) in
              if acc.status = "conflict" then {acc with assumptions}
              else if next.status = "conflict" || next.status = "unsupported" then
                {next with reason=callee ^ ": " ^ next.reason; paths=callee :: next.paths; assumptions}
              else if acc.status = "unsupported" then {acc with assumptions}
              else conditional assumptions
            in
            let result = List.fold_left merge verdict deps in
            Hashtbl.replace solved symbol result;
            result
  in
  Hashtbl.fold (fun symbol _ acc -> (symbol, resolve symbol) :: acc) t.reports []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let find results symbol = List.assoc_opt symbol results
