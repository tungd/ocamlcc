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
  | Thunk of env_entry Ident.Map.t * function_param list * function_body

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

type t = {
  sigs : (string, signature) Hashtbl.t;
  funs : (string, unit_fn) Hashtbl.t;
  ident_to_canon : (Ident.t, string) Hashtbl.t;
}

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

let seed_builtins sigs =
  let add names s = List.iter (fun n -> Hashtbl.replace sigs n s) names in
  add [
    "Stdlib.open_in"; "Stdlib.open_in_bin"; "Stdlib.open_out"; "Stdlib.open_out_bin";
    "Unix.openfile"; "Unix.socket";
    "caml_ml_open_descriptor_in"; "caml_ml_open_descriptor_out";
    "arc_unix_open"; "arc_unix_socket"; "unix_open"; "unix_socket";
  ] { opens_result = true; param_roles = [] };
  add [
    "Stdlib.input_char"; "Stdlib.input_byte"; "Stdlib.input_line"; "Stdlib.input";
    "Stdlib.really_input"; "Stdlib.output_string"; "Stdlib.output_char";
    "Stdlib.output_bytes"; "Stdlib.output"; "Stdlib.flush";
    "Stdlib.seek_in"; "Stdlib.seek_out"; "Stdlib.pos_in"; "Stdlib.pos_out";
    "Stdlib.in_channel_length"; "Stdlib.out_channel_length";
    "Unix.read"; "Unix.write"; "Unix.single_write"; "Unix.lseek";
    "arc_unix_read"; "arc_unix_write"; "unix_read"; "unix_write";
    "caml_ml_input_char"; "caml_ml_input"; "caml_ml_output"; "caml_ml_output_char"; "caml_ml_flush";
  ] { opens_result = false; param_roles = [0, Borrows] };
  add [
    "Stdlib.close_in"; "Stdlib.close_in_noerr"; "Stdlib.close_out"; "Stdlib.close_out_noerr";
    "Unix.close"; "arc_unix_close"; "unix_close"; "caml_ml_close_channel";
  ] { opens_result = false; param_roles = [0, Closes] }

let create () =
  let sigs = Hashtbl.create 64 in
  seed_builtins sigs;
  { sigs; funs = Hashtbl.create 32; ident_to_canon = Hashtbl.create 32 }

let add_signature t ~canonical s = Hashtbl.replace t.sigs canonical s

let add_contract t ~modname (spec : Contracts.t) =
  Option.iter (fun s -> add_signature t ~canonical:(modname ^ "." ^ spec.name) s)
    (signature_of_contract spec)

let add_implementation t ~modname (structure : structure) (_sg : Types.signature) =
  let rec visit prefix items =
    List.iter (fun item ->
      match item.str_desc with
      | Tstr_value (_, bindings) ->
          List.iter (fun vb ->
            match vb.vb_pat.pat_desc, vb.vb_expr.exp_desc with
            | Tpat_var (id, name, _), Texp_function (params, body) ->
                let canonical = prefix ^ "." ^ name.txt in
                Hashtbl.replace t.ident_to_canon id canonical;
                let contract = Hashtbl.find_opt t.sigs canonical in
                Hashtbl.replace t.funs canonical { canonical; params; body; contract }
            | _ -> ()) bindings
      | Tstr_module { mb_name = { txt = Some name; _ }; mb_expr; _ } ->
          visit_mod (prefix ^ "." ^ name) mb_expr
      | _ -> ()) items
  and visit_mod prefix m =
    match m.mod_desc with
    | Tmod_structure s -> visit prefix s.str_items
    | Tmod_constraint (inner, _, _, _) -> visit_mod prefix inner
    | _ -> ()
  in
  visit modname structure.str_items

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

(* The raw Unix open primitive returns either a descriptor or -errno.
   Calling it alone cannot establish ownership. Recognize the typed sign
   test on its own result, including zero on the success path. *)
let checks_open_status id open_fn guard =
  let primitive name = function
    | { exp_desc = Texp_ident (_, _, { val_kind = Val_prim p; _ }); _ } ->
        p.prim_name = name
    | _ -> false
  in
  match guard.exp_desc with
  | Texp_apply (lt, [_, Arg { exp_desc = Texp_ident (Path.Pident tested, _, _); _ };
                     _, Arg { exp_desc = Texp_constant (Const_int 0); _ }]) ->
      Ident.same id tested && primitive "arc_unix_openfile" open_fn && primitive "%lessthan" lt
  | _ -> false

let analyze_fn t (fn : unit_fn) =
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
    | _ -> Unknown
  in
  let resolve_callee fn_expr =
    match fn_expr.exp_desc with
    | Texp_ident (path, _, vd) ->
        let parts =
          match Path.flatten path with
          | `Ok (head, rest) ->
              let head_name = normalize_stdlib (Ident.name head) in
              head_name :: rest
          | `Contains_apply -> [Path.name path]
        in
        let display = String.concat "." parts in
        let prim = match vd.val_kind with Val_prim p -> Some p.prim_name | _ -> None in
        let local_canon = match path with Path.Pident id -> Hashtbl.find_opt t.ident_to_canon id | _ -> None in
        let alt_display =
          if String.starts_with ~prefix:"Stdlib." display then None
          else Some ("Stdlib." ^ display)
        in
        (display, local_canon, prim, alt_display)
    | _ -> ("<expr>", None, None, None)
  in
  let lookup_sig fn_expr =
    let display, local_canon, prim, alt_display = resolve_callee fn_expr in
    let try_find = function Some k -> Hashtbl.find_opt t.sigs k | None -> None in
    let sig_opt =
      match try_find local_canon with
      | Some _ as s -> s
      | None ->
          match Hashtbl.find_opt t.sigs display with
          | Some _ as s -> s
          | None ->
              match try_find alt_display with
              | Some _ as s -> s
              | None -> try_find prim
    in
    display, prim, sig_opt
  in
  let is_fun_protect display =
    display = "Fun.protect" || display = "Stdlib.Fun.protect"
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
  let rec eval ~allow_handle_closure env st e =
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
           vb_expr = { exp_desc = Texp_apply (open_fn, ([_, Arg _; _, Arg _; _, Arg _] as args)); _ };
           _ }],
        { exp_desc = Texp_ifthenelse (guard, failure, Some success); _ })
      when checks_open_status id open_fn guard ->
        let opened = eval_apply ~checked_open:true ~hint:None env st open_fn args loc_label in
        merge_step opened (fun st ->
          let failed = eval ~allow_handle_closure (bind_pattern env pat Unknown) st failure in
          let h = fresh_handle name.txt Owned in
          let passed = eval ~allow_handle_closure (bind_pattern env pat (Handles [h]))
              (IntMap.add h Open st) success in
          join_branches failed passed)
    | Texp_let (Nonrecursive, bindings, body) ->
        let rec step cur_env res = function
          | [] ->
              merge_step res (fun s -> eval ~allow_handle_closure cur_env s body)
          | vb :: rest ->
              match vb.vb_pat.pat_desc, vb.vb_expr.exp_desc with
              | Tpat_var (id, _, _), Texp_function (params, fbody) ->
                  let env' = Ident.Map.add id (Thunk (cur_env, params, fbody)) cur_env in
                  step env' res rest
              | _ ->
                  let res' =
                    merge_step res (fun s ->
                      let label_hint =
                        match vb.vb_pat.pat_desc with Tpat_var (_, nm, _) -> Some nm.txt | _ -> None
                      in
                      let (n, ex, v) = eval_with_label ~allow_handle_closure label_hint cur_env s vb.vb_expr in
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
                Ident.Map.add id (Thunk (env, params, fbody)) acc
            | _ -> acc) env bindings
        in
        eval ~allow_handle_closure cur_env st body
    | Texp_sequence (first, second) ->
        let res1 = eval ~allow_handle_closure:false env st first in
        merge_step res1 (fun s -> eval ~allow_handle_closure env s second)
    | Texp_ifthenelse (cond, yes, no_opt) ->
        merge_step (eval ~allow_handle_closure:false env st cond) (fun sc ->
          let taken = eval ~allow_handle_closure env sc yes in
          let other = match no_opt with
            | Some no -> eval ~allow_handle_closure env sc no
            | None -> (Some sc, None, Unknown)
          in
          join_branches taken other)
    | Texp_match (subj, cases, [], _) ->
        let (ns, exs, vs) = eval ~allow_handle_closure:false env st subj in
        (match ns with
         | None -> (None, exs, Unknown)
         | Some ss ->
             let vcases =
               List.filter_map (fun (case : computation case) ->
                 match split_pattern case.c_lhs with
                 | Some pat, None -> Some { case with c_lhs = pat }
                 | _ -> None) cases
             in
             eval_cases ~allow_handle_closure env ss exs vs vcases)
    | Texp_try (body, cases, _) ->
        let (nb, exb, vb) = eval ~allow_handle_closure env st body in
        (match exb with
         | None -> (nb, None, vb)
         | Some se ->
             let catch_all = ref false in
             let n, ex, v = List.fold_left (fun acc (case : value case) ->
               (match case.c_lhs.pat_desc, case.c_guard with
                | (Tpat_var _ | Tpat_any), None -> catch_all := true
                | _ -> ());
               let cenv = bind_pattern env case.c_lhs Unknown in
               join_branches acc (eval ~allow_handle_closure cenv se case.c_rhs))
               (nb, None, vb) cases in
             (n, (if !catch_all then ex else join_opt_state (Some se) ex), v))
    | Texp_tuple es ->
        eval_list ~allow_handle_closure env st (List.map snd es) (fun vs -> Tuple vs)
    | Texp_construct (_, c, args) ->
        eval_list ~allow_handle_closure env st args (fun vs ->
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
        eval_list ~allow_handle_closure env st exprs (fun vs ->
          List.iter (fun v ->
            List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via record/ref"))
              (handles_in_aval v)) vs;
          Unknown)
    | Texp_array (_, es) ->
        eval_list ~allow_handle_closure env st es (fun vs ->
          List.iter (fun v ->
            List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via array"))
              (handles_in_aval v)) vs;
          Unknown)
    | Texp_setfield (recv, _, _, value) ->
        let (n1, ex1, _) = eval ~allow_handle_closure:false env st recv in
        merge_step (n1, ex1, Unknown) (fun s ->
          let (n2, ex2, v) = eval ~allow_handle_closure:false env s value in
          List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via mutable field"))
            (handles_in_aval v);
          (n2, ex2, Unknown))
    | Texp_function (_params, fbody) ->
        (* Inspect free variables only when closure is not directly consumed by Fun.protect. *)
        let captured = ref [] in
        let rec scan_env_ids () =
          Ident.Map.iter (fun id entry ->
            match entry with
            | Val v ->
                List.iter (fun h ->
                  if IntMap.mem h st && not (List.mem h !captured) then
                    captured := h :: !captured) (handles_in_aval v)
            | Thunk _ -> ()) env
        in
        scan_env_ids ();
        let (n, ex, _ret) = match fbody with
          | Tfunction_body be -> eval ~allow_handle_closure:true env st be
          | Tfunction_cases _ -> (Some st, None, Unknown)
        in
        ignore (n, ex);
        (* Conservative closure capture check via typedtree free vars of fbody. *)
        let free_handles = free_handles_in_body env st fbody in
        if not allow_handle_closure then
          List.iter (fun h -> add_error ("resource " ^ label_of h ^ " escapes via closure")) free_handles;
        (Some st, None, Possible_handles free_handles)
    | Texp_apply (fn_expr, raw_args) ->
        eval_apply ~hint:None env st fn_expr raw_args loc_label
    | _ ->
        (Some st, None, Unknown)

  and eval_with_label ~allow_handle_closure hint env st e =
    match e.exp_desc with
    | Texp_apply (fn_expr, raw_args) ->
        let loc_label () =
          match hint with Some h -> h | None -> Printf.sprintf "L%d" e.exp_loc.loc_start.pos_lnum
        in
        eval_apply ~hint env st fn_expr raw_args loc_label
    | _ -> eval ~allow_handle_closure env st e

  and eval_list ~allow_handle_closure env st exprs wrap =
    let rec loop cur_st ex_acc vals = function
      | [] -> (Some cur_st, ex_acc, wrap (List.rev vals))
      | e :: rest ->
          let (n, ex, v) = eval ~allow_handle_closure env cur_st e in
          let ex_acc' = join_opt_state ex_acc ex in
          match n with
          | None -> (None, ex_acc', Unknown)
          | Some s' -> loop s' ex_acc' (v :: vals) rest
    in
    loop st None [] exprs

  and eval_cases ~allow_handle_closure env st ex_in subj_val (cases : value case list) =
    List.fold_left (fun acc (case : value case) ->
      let cenv = bind_pattern env case.c_lhs subj_val in
      join_branches acc (eval ~allow_handle_closure cenv st case.c_rhs))
      (None, ex_in, Unknown) cases

  and run_thunk env st arg_expr =
    match arg_expr.exp_desc with
    | Texp_function (_params, Tfunction_body body) ->
        eval ~allow_handle_closure:false env st body
    | Texp_ident (Path.Pident id, _, _) ->
        (match Ident.Map.find_opt id env with
         | Some (Thunk (fenv, _params, Tfunction_body body)) ->
             eval ~allow_handle_closure:false fenv st body
         | _ ->
             add_error "unresolved Fun.protect callback";
             (Some st, Some st, Unknown))
    | _ ->
        add_error "unresolved Fun.protect callback";
        (Some st, Some st, Unknown)

  and eval_apply ?(checked_open=false) ~hint env st fn_expr raw_args loc_label =
    let display, prim, sig_opt = lookup_sig fn_expr in
    if prim = Some "arc_unix_openfile" && not checked_open then begin
      touched := true;
      add_error "unchecked arc_unix_openfile result can leak a descriptor"
    end;
    if is_fun_protect display then begin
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
    end else begin
      let pos_args =
        List.filter_map (function (_, Arg e) -> Some e | _ -> None) raw_args
      in
      let (n, ex, arg_tuple) = eval_list ~allow_handle_closure:false env st pos_args (fun vs -> Tuple vs) in
      let arg_vals = match arg_tuple with Tuple vs -> vs | _ -> [] in
      match n with
      | None -> (None, ex, Unknown)
      | Some cur_st ->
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

  and free_handles_in_body env st fbody =
    let found = ref [] in
    let record id =
      match Ident.Map.find_opt id env with
      | Some (Val v) ->
          List.iter (fun h ->
            if IntMap.mem h st && not (List.mem h !found) then found := h :: !found)
            (handles_in_aval v)
      | _ -> ()
    in
    let rec walk_expr e =
      match e.exp_desc with
      | Texp_ident (Path.Pident id, _, _) -> record id
      | Texp_let (_, vbs, b) ->
          List.iter (fun vb -> walk_expr vb.vb_expr) vbs;
          walk_expr b
      | Texp_apply (f, args) ->
          walk_expr f;
          List.iter (function (_, Arg a) -> walk_expr a | (_, Omitted _) -> ()) args
      | Texp_sequence (a, b) -> walk_expr a; walk_expr b
      | Texp_ifthenelse (c, y, no) -> walk_expr c; walk_expr y; Option.iter walk_expr no
      | Texp_tuple es -> List.iter (fun (_, x) -> walk_expr x) es
      | Texp_array (_, es) | Texp_construct (_, _, es) -> List.iter walk_expr es
      | Texp_match (s, cs, _, _) ->
          walk_expr s;
          List.iter (fun (c : computation case) -> walk_expr c.c_rhs) cs
      | Texp_try (s, cs, _) ->
          walk_expr s;
          List.iter (fun (c : value case) -> walk_expr c.c_rhs) cs
      | Texp_function (_, Tfunction_body b) -> walk_expr b
      | Texp_function (_, Tfunction_cases { cases; _ }) ->
          List.iter (fun c -> walk_expr c.c_rhs) cases
      | _ -> ()
    in
    (match fbody with
     | Tfunction_body b -> walk_expr b
     | Tfunction_cases { cases; _ } -> List.iter (fun c -> walk_expr c.c_rhs) cases);
    List.rev !found
  in

  (* Bind function parameters and initial resource states from contract. *)
  let init_env = ref Ident.Map.empty in
  let init_st = ref IntMap.empty in
  let param_roles = match fn.contract with Some c -> c.param_roles | None -> [] in
  List.iteri (fun idx param ->
    match param.fp_kind with
    | Tparam_pat pat ->
        (match List.assoc_opt idx param_roles with
         | Some role ->
             let lbl =
               match pat.pat_desc with Tpat_var (_, nm, _) -> nm.txt | _ -> Printf.sprintf "arg%d" idx
             in
             let kind = match role with Closes -> Must_close_param | Borrows -> Borrowed_param | Opens -> Owned in
             let hid = fresh_handle lbl kind in
             init_st := IntMap.add hid Open !init_st;
             init_env := bind_pattern !init_env pat (Handles [hid])
         | None ->
             init_env := bind_pattern !init_env pat Unknown)
    | Tparam_optional_default _ -> ()) fn.params;

  let (final_norm, final_ex, ret_val) =
    match fn.body with
    | Tfunction_body body_expr ->
        eval ~allow_handle_closure:false !init_env !init_st body_expr
    | Tfunction_cases { cases; _ } ->
        eval_cases ~allow_handle_closure:false !init_env !init_st None Unknown cases
  in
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

  if not !touched then None
  else
    let errs = List.rev !errors in
    if errs = [] then Some (fn.canonical, { status = "proved"; reason = ""; paths = [] })
    else Some (fn.canonical, { status = "conflict"; reason = String.concat "; " errs; paths = errs })

let solve t =
  Hashtbl.fold (fun _canonical fn acc ->
    match analyze_fn t fn with
    | Some pair -> pair :: acc
    | None -> acc) t.funs []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let find results symbol = List.assoc_opt symbol results
