open Lambda

module Static = struct
  type t =
    | Callback of Ident.t * lfunction
    | Integer of int

  type key = Function_id of Ident.t | Constant of int

  let key = function
    | Callback (id, _) -> Function_id id
    | Integer n -> Constant n
end

module Clone = struct
  type t = {
    entry : Ident.t;
    definitions : rec_binding list;
    captures : Ident.t list;
    recursive : bool;
    mutable used : bool;
  }

  let bind clone body =
    if not clone.used then body else
    match clone.definitions with
    | [{id; def}] when not clone.recursive ->
        Llet (Alias, Pgenval, id, Lfunction def, body)
    | definitions -> Lletrec (definitions, body)
end

module Scope = struct
  type t = {
    depth : int;
    mutable clones : ((Ident.t * Static.key option list) * Clone.t) list;
  }

  let create depth = { depth; clones = [] }
  let latest a b = if a.depth >= b.depth then a else b
  let find scope key = List.assoc_opt key scope.clones
  let add scope key clone = scope.clones <- (key, clone) :: scope.clones
  let bind scope body =
    List.fold_left (fun body (_, clone) -> Clone.bind clone body) body scope.clones
end

let inline_allowed (def : lfunction) =
  def.kind = Curried && def.attr.inline <> Never_inline

let rec exists predicate expr =
  predicate expr
  || let found = ref false in
     iter_head_constructor (fun child -> if not !found then found := exists predicate child) expr;
     !found

let rec size expr =
  let count = ref 1 in
  iter_head_constructor (fun child -> count := !count + size child) expr;
  !count

(* A literal callback is moved to its one call, a named one is repeated. *)
let named_callback_limit = 64
let literal_callback_limit = 192
let is_callback ~limit def = inline_allowed def && size def.body <= limit
let is_literal_callback = is_callback ~limit:literal_callback_limit

let is_var id = function Lvar v -> Ident.same v id | _ -> false

module Reachable = Digraph.Reachability (Ident.Set)

module Group = struct
  type t = {
    members : rec_binding list;
    defs : lfunction Ident.Map.t;
    calls : (lfunction * lambda list) list option Lazy.t;
    recursive : bool;
  }

  let find group id = Ident.Map.find_opt id group.defs

  let calls defs members =
    let calls = ref (Some []) in
    let rec visit expr = match !calls, expr with
      | None, _ -> ()
      | Some prior, Lapply { ap_func = Lvar id; ap_args; ap_inlined; _ }
        when Ident.Map.mem id defs ->
          let callee = Ident.Map.find id defs in
          if ap_inlined = Never_inline || List.length callee.params <> List.length ap_args then
            calls := None
          else begin
            calls := Some ((callee, ap_args) :: prior);
            List.iter visit ap_args
          end
      | Some _, Lvar id when Ident.Map.mem id defs -> calls := None
      | Some _, expr -> iter_head_constructor visit expr
    in
    List.iter (fun rb -> visit rb.def.body) members;
    !calls

  let create ~recursive members =
    let defs = List.fold_left (fun defs rb -> Ident.Map.add rb.id rb.def defs)
        Ident.Map.empty members in
    { members; defs; recursive; calls = lazy (calls defs members) }

  let components definitions =
    Lambda_scc.components definitions (Lambda_scc.dependencies definitions)
    |> List.map (create ~recursive:true)

  let drop_unused definitions body =
    let deps = Lambda_scc.dependencies definitions in
    let expand id queue =
      Option.fold ~none:queue ~some:(fun ids -> Ident.Set.fold List.cons ids queue)
        (Ident.Map.find_opt id deps) in
    let needed = Reachable.collect ~expand (Ident.Set.elements (free_variables body)) in
    List.filter (fun rb -> Ident.Set.mem rb.id needed) definitions
end

module Procedure = struct
  type t = {
    entry : rec_binding;
    group : Group.t;
    reachable : Group.t option Lazy.t;
      (* with the functions of its [let rec] that only the entry calls *)
    siblings : Ident.Set.t Lazy.t;
      (* the functions of its [let rec], if they need no closure *)
    scope : Scope.t;
    callback : bool Lazy.t;  (* small enough to replace a call to it *)
    cloned : int ref;
  }

  let create ~literal ~definitions entry (group : Group.t) scope =
    let limit = if literal then literal_callback_limit else named_callback_limit in
    let reachable = lazy (
      if List.compare_lengths group.members definitions >= 0 then None
      else
        let members = Group.drop_unused definitions (Lvar entry.id) in
        if List.compare_lengths members group.members > 0
        then Some (Group.create ~recursive:true members) else None) in
    let siblings = lazy (
      let ids = Ident.Set.of_list (List.map (fun rb -> rb.id) definitions) in
      if List.for_all (fun rb -> Ident.Set.subset (free_variables (Lfunction rb.def)) ids) definitions
      then ids else Ident.Set.empty) in
    { entry; group; reachable; siblings; scope; cloned = ref 0;
      callback = lazy (not group.recursive && is_callback ~limit entry.def) }
end

module Context = struct
  type t = {
    scope_depth : int;
    definitions : Procedure.t Ident.Map.t;
    references : Ident.Set.t;
    templates : int;  (* how many template copies enclose this point *)
  }

  let empty =
    { scope_depth = 0; definitions = Ident.Map.empty; references = Ident.Set.empty; templates = 0 }
  let enter context = Scope.create (context.scope_depth + 1)

  let add context (fn : Procedure.t) =
    { context with scope_depth = fn.scope.depth;
      definitions = Ident.Map.add fn.entry.id fn context.definitions }

  let bind_value context id rhs =
    let promotable = match rhs with
      | Lprim (Pmakeblock (0, Mutable, _), [_], _) -> true
      | Lvar alias -> Ident.Set.mem alias context.references
      | _ -> false
    in
    if promotable then { context with references = Ident.Set.add id context.references }
    else context

  let find context id = Ident.Map.find_opt id context.definitions

  let is_callback context = function
    | Lvar id -> Option.fold ~none:false ~some:(fun fn -> Lazy.force fn.Procedure.callback)
        (find context id)
    | _ -> false
end

module Uses = struct
  type t = Unused | Specialized | Incompatible

  let combine x y = match x, y with
    | Incompatible, _ | _, Incompatible -> Incompatible
    | Specialized, _ | _, Specialized -> Specialized
    | Unused, Unused -> Unused

  let children visit initial expr =
    let uses = ref initial in
    iter_head_constructor (fun child ->
      if !uses <> Incompatible then uses := combine !uses (visit child)) expr;
    !uses
end

let invariant_parameters group seed value =
  let open Sys_util.Option_syntax in
  let* calls = Lazy.force group.Group.calls in
  let forwarding =
    List.fold_left (fun map ((callee : lfunction), args) ->
      List.fold_left2 (fun map (formal, _) arg ->
        match arg with
        | Lvar source ->
            Ident.Map.update source (fun targets -> Some (formal :: Option.value ~default:[] targets)) map
        | _ -> map)
        map callee.params args) Ident.Map.empty calls
  in
  let expand source rest =
    Option.fold ~none:rest ~some:(fun params -> params @ rest) (Ident.Map.find_opt source forwarding)
  in
  let params = Reachable.collect ~expand [seed] in
  let active id = Ident.Set.mem id params in
  let known_argument = function
    | Lvar id -> active id
    | Lconst (Const_int n) -> Static.key value = Constant n
    | _ -> false
  in
  let stable = List.for_all (fun ((callee : lfunction), args) ->
    List.for_all2 (fun (formal, _) arg -> not (active formal) || known_argument arg)
      callee.params args) calls in
  if not stable then None
  else
    let open Uses in
    let rec visit = function
      | Lapply { ap_func = Lvar fn; ap_args; _ } when Ident.Map.mem fn group.defs ->
          let def = Ident.Map.find fn group.defs in
          List.fold_left2 (fun acc (param, _) arg ->
            if active param then acc else combine acc (visit arg))
            Unused def.params ap_args
      | Lapply { ap_func = Lvar fn; ap_args; ap_inlined; _ } when active fn ->
          (match value with
           | Static.Callback (_, def) when List.length def.params = List.length ap_args
                                           && ap_inlined <> Never_inline ->
               List.fold_left (fun acc arg -> combine acc (visit arg)) Specialized ap_args
           | _ -> Incompatible)
      | expr ->
          let tested = function Lvar id -> active id | _ -> false in
          let initial = match value, expr with
            | Static.Integer _, (Lifthenelse (test, _, _) | Lswitch (test, _, _))
              when tested test -> Specialized
            | Static.Integer _, Lprim (Pintcomp _, [lhs; rhs], _)
              when tested lhs || tested rhs -> Specialized
            | Static.Callback _, Lvar id when active id -> Incompatible
            | _ -> Unused
          in
          children visit initial expr
    in
    let uses = List.fold_left (fun uses rb -> combine uses (visit rb.def.body)) Unused group.members in
    if uses = Specialized then Some params else None

module Plan = struct
  type t = {
    scope : Scope.t;
    key : Static.key option list;
    values : Static.t Ident.Map.t;
  }

  let choose context (proc : Procedure.t) args =
    let add ((at, values) as state) (param, _) arg =
      let candidate = match arg with
        | Lconst (Const_int n) -> Some (Static.Integer n, proc.scope)
        | Lvar id ->
            (match Context.find context id with
             | Some fn when Lazy.force fn.callback ->
                 Some (Static.Callback (id, fn.entry.def), fn.scope)
             | _ -> None)
        | _ -> None
      in
      let selected = Option.bind candidate (fun (value, scope) ->
        Option.map (fun params -> value, scope, params) (invariant_parameters proc.group param value)) in
      match selected with
      | Some (value, scope, params) when Ident.Set.for_all (fun param ->
          Option.fold ~none:true ~some:(fun old -> Static.key old = Static.key value)
            (Ident.Map.find_opt param values)) params ->
          Scope.latest at scope,
          Ident.Set.fold (fun param values -> Ident.Map.add param value values) params values
      | _ -> state
    in
    let params = proc.entry.def.params in
    let scope, values = List.fold_left2 add (proc.scope, Ident.Map.empty) params args in
    (* A backedge can tie two entry parameters together. They still need
       the same value on the original call before either can be dropped. *)
    let matches_call (id, _) arg =
      match Ident.Map.find_opt id values, arg with
      | None, _ -> true
      | Some (Static.Callback (fn, _)), Lvar supplied -> Ident.same fn supplied
      | Some (Static.Integer expected), Lconst (Const_int n) -> n = expected
      | _ -> false
    in
    if Ident.Map.is_empty values || not (List.for_all2 matches_call params args)
    then None
    else
      let key = List.map (fun (id, _) -> Option.map Static.key (Ident.Map.find_opt id values))
        params in
      Some { scope; key; values }

  let keeps plan (param, _) = not (Ident.Map.mem param plan.values)
  let arguments plan params args =
    List.filter_map Fun.id (List.map2 (fun param arg ->
      if keeps plan param then Some arg else None) params args)
end

module Template = struct
  type t = { def : lfunction; link : lambda -> lambda }

  let max_depth = 4
end

(* Uses of a variable other than calling it. *)
let rec escapes id = function
  | Lapply { ap_func = Lvar fn; ap_args; _ } when Ident.same fn id -> List.exists (escapes id) ap_args
  | Lvar other -> Ident.same other id
  | expr ->
      let found = ref false in
      iter_head_constructor (fun child -> if not !found then found := escapes id child) expr;
      !found

(* Calls to a variable that [let rec] does not define. In a closed body these
   are the places where a callback can be copied. *)
let parameter_calls expr =
  let rec count local expr =
    let local = match expr with
      | Lletrec (group, _) -> List.fold_left (fun ids rb -> Ident.Set.add rb.id ids) local group
      | _ -> local in
    let calls = ref (match expr with
      | Lapply { ap_func = Lvar id; _ } when not (Ident.Set.mem id local) -> 1
      | _ -> 0) in
    iter_head_constructor (fun child -> calls := !calls + count local child) expr;
    !calls
  in
  count Ident.Set.empty expr

(* Apply the result of [body] to more arguments, which must be variables or
   constants because they move past its bindings. *)
let rec apply_result args call = function
  | expr when args = [] -> expr
  | Llet (mode, kind, id, rhs, body) -> Llet (mode, kind, id, rhs, apply_result args call body)
  | Lletrec (group, body) -> Lletrec (group, apply_result args call body)
  | Lsequence (first, body) -> Lsequence (first, apply_result args call body)
  | Lapply inner -> Lapply { inner with ap_args = inner.ap_args @ args }
  | expr -> Lapply { call with ap_func = expr; ap_args = args }

let bind_args params args body =
  List.fold_right2 (fun (param, kind) arg body -> Llet (Strict, kind, param, arg, body))
    params args body

let apply_clone id args captures call =
  let args = args @ List.map (fun id -> Lvar id) captures in
  let args = if args = [] then [lambda_unit] else args in
  Lapply { call with ap_func = Lvar id; ap_args = args }

let build ~copy (proc : Procedure.t) (plan : Plan.t) =
  let fresh = List.fold_left (fun map rb -> Ident.Map.add rb.id (Ident.rename rb.id) map)
    Ident.Map.empty proc.group.members in
  let rec rewrite = function
    | Lapply ({ ap_func = Lvar fn; ap_args; _ } as call) as expr ->
        (match Group.find proc.group fn with
         | Some callee ->
             let ap_args = Plan.arguments plan callee.params ap_args |> List.map rewrite in
             Lapply { call with ap_func = Lvar (Ident.Map.find fn fresh); ap_args }
         | None ->
             match Ident.Map.find_opt fn plan.values with
             | Some (Static.Callback (_, def)) ->
                 let def = copy def in
                 bind_args def.params (List.map rewrite ap_args) def.body
             | _ -> shallow_map rewrite expr)
    | Lvar param as expr ->
        (match Ident.Map.find_opt param plan.values with
         | Some (Static.Integer n) -> Lconst (Const_int n)
         | _ -> expr)
    | expr -> shallow_map rewrite expr
  in
  let bodies = List.map (fun rb ->
    Ident.Map.find rb.id fresh, rb.def, List.filter (Plan.keeps plan) rb.def.params, rewrite rb.def.body)
    proc.group.members in
  let captures = List.fold_left (fun all (_, _, params, body) ->
    let free = List.fold_left (fun free (param, _) -> Ident.Set.remove param free)
        (free_variables body) params in
    Ident.Set.union all free) Ident.Set.empty bodies in
  let captures = Ident.Map.fold (fun _ fresh free -> Ident.Set.remove fresh free) fresh captures in
  (* The clone is bound inside the [let rec], where these are visible. *)
  let captures = Ident.Set.diff captures (Lazy.force proc.siblings) in
  (* Lift immutable values. A free mutable slot would need to be shared
     with the original lexical scope instead of copied. *)
  if List.exists (fun (_, _, _, body) ->
    exists (function Lmutvar slot | Lassign (slot, _) -> Ident.Set.mem slot captures
                    | _ -> false) body) bodies
  then None
  else
    let captures = Ident.Set.elements captures in
    let clone_ids = Ident.Map.fold (fun _ id ids -> Ident.Set.add id ids) fresh Ident.Set.empty in
    let rec append_captures = function
      | Lapply ({ ap_func = Lvar fn; ap_args; _ } as call) when Ident.Set.mem fn clone_ids ->
          apply_clone fn (List.map append_captures ap_args) captures call
      | expr -> shallow_map append_captures expr
    in
    let rebuild (id, (def : lfunction), params, body) =
      let body = if proc.group.recursive then append_captures body else body in
      let capture_params = List.map Ident.rename captures in
      let renamings = List.fold_left2 (fun map old fresh -> Ident.Map.add old fresh map)
          Ident.Map.empty captures capture_params in
      let body = rename renamings body in
      let params = params @ List.map (fun id -> id, Pgenval) capture_params in
      let params = if params = [] then [Ident.create_local "unit", Pintval] else params in
      let def = copy (lfunction' ~kind:def.kind ~params ~return:def.return
        ~body ~attr:def.attr ~loc:def.loc) in
      { id; def }
    in
    if List.exists (fun (_, _, params, _) -> List.length params + List.length captures > max_arity ()) bodies
    then None
    else Some { Clone.entry = Ident.Map.find proc.entry.id fresh; captures;
      definitions = List.map rebuild bodies; recursive = proc.group.recursive; used = false }

module Tail_loop = struct
  let convert ~copy id def args captures =
    let open Sys_util.Option_syntax in
    let def = copy def in
    let dynamic = List.length def.params - List.length captures in
    let params, capture_params = List.take dynamic def.params, List.drop dynamic def.params in
    let slots = List.map (fun (param, kind) -> Ident.rename param, kind) params in
    let initial = List.map (fun (param, kind) -> Ident.rename param, kind) params in
    let running, result = Ident.create_local "running", Ident.create_local "result" in
    let const n = Lconst (Const_int n) in
    let reads_self = exists (function
      | Lvar fn -> Ident.same fn id
      | _ -> false) in
    let rec tail = function
      | Lapply { ap_func = Lvar fn; ap_args; ap_tailcall; _ } when Ident.same fn id ->
          let args = List.take dynamic ap_args in
          if ap_tailcall = Tailcall_expectation false || List.exists reads_self args then None
          else
            let temps = List.map (fun (slot, kind) -> Ident.rename slot, kind) slots in
            let stores = List.map2 (fun (slot, _) (temp, _) -> Lassign (slot, Lvar temp)) slots temps in
            Some (bind_args temps args (make_sequence Fun.id stores))
      | Llet (mode, kind, var, rhs, body) when not (reads_self rhs) ->
          let+ body = tail body in Llet (mode, kind, var, rhs, body)
      | Lsequence (action, body) when not (reads_self action) ->
          let+ body = tail body in Lsequence (action, body)
      | Lifthenelse (test, yes, no) when not (reads_self test) ->
          let* yes = tail yes in
          let+ no = tail no in
          Lifthenelse (test, yes, no)
      | Lswitch (test, cases, loc) when not (reads_self test) ->
          let* sw_consts = arms cases.sw_consts in
          let* sw_blocks = arms cases.sw_blocks in
          let+ sw_failaction = match cases.sw_failaction with
            | Some fail -> Option.map Option.some (tail fail)
            | None -> Some None in
          Lswitch (test, { cases with sw_consts; sw_blocks; sw_failaction }, loc)
      | expr when not (reads_self expr) ->
          Some (Lsequence (Lassign (result, expr), Lassign (running, const 0)))
      | _ -> None
    and arms = function
      | [] -> Some []
      | (key, arm) :: rest ->
          let* arm = tail arm in
          let+ rest = arms rest in
          (key, arm) :: rest
    in
    if not (reads_self def.body) then None
    else
      let+ body = tail def.body in
      let iteration = bind_args params (List.map (fun (slot, _) -> Lmutvar slot) slots) body in
      let loop = Lsequence (Lwhile (Lmutvar running, iteration), Lmutvar result) in
      let loop = Lmutlet (Pintval, running, const 1, Lmutlet (Pgenval, result, lambda_unit, loop)) in
      let loop = List.fold_right2 (fun (slot, kind) (init, _) body ->
        Lmutlet (kind, slot, Lvar init, body)) slots initial loop in
      let loop = List.fold_right2 (fun (param, kind) captured body ->
        Llet (Alias, kind, param, Lvar captured, body)) capture_params captures loop in
      bind_args initial args loop
end

let specialize ~copy ~template ~template_budget ~budget ~inline_limit code =
  let rec count_calls counts expr =
    (match expr with
     | Lapply { ap_func = Lvar id; ap_inlined; _ } when ap_inlined <> Never_inline ->
         counts := Ident.Map.update id (function None -> Some 1 | Some n -> Some (n + 1)) !counts
     | _ -> ());
    iter_head_constructor (count_calls counts) expr
  in
  let calls = ref Ident.Map.empty in
  count_calls calls code;
  let calls = !calls in
  let worth_cloning (proc : Procedure.t) =
    proc.group.recursive
    || (Option.value ~default:0 (Ident.Map.find_opt proc.entry.id calls) > 1
        && size proc.entry.def.body > inline_limit)
  in
  let loop_budget = ref (2 * budget) in
  let budget = ref budget in
  let template_budget = ref template_budget in
  let find_clone (proc : Procedure.t) (plan : Plan.t) =
    let key = proc.entry.id, plan.key in
    match Scope.find plan.scope key with
    | Some _ as cached -> cached
    | None when !(proc.cloned) < 4 && !budget > 0 ->
        (match build ~copy proc plan with
         | Some clone ->
             let cost = List.fold_left (fun n rb -> n + size rb.def.body) 0 clone.definitions in
             if cost > !budget then None
             else begin
               budget := !budget - cost;
               incr proc.cloned;
               Scope.add plan.scope key clone;
               Some clone
             end
         | None -> None)
    | None -> None
  in
  let register ?(literal = false) ?(definitions = []) scope context groups =
    List.fold_left (fun (context, procedures) group ->
      List.fold_left (fun (context, procedures) entry ->
        let fn = Procedure.create ~literal ~definitions entry group scope in
        Context.add context fn, fn :: procedures)
        (context, procedures) group.Group.members) (context, []) groups
  in
  (* Give each literal callback a name in a new scope, so that a clone for it
     can be bound next to it. *)
  let name_callback scope context def =
    let id = Ident.create_local "callback" in
    let group = Group.create ~recursive:false [{ id; def }] in
    let context, _ = register ~literal:true scope context [group] in
    id, context
  in
  let bind_callbacks callbacks body =
    List.fold_left (fun body (id, def) -> Llet (Alias, Pgenval, id, Lfunction def, body))
      body callbacks
  in
  let rec visit context = function
    | Llet (mode, kind, id, Lfunction def, body) ->
        let def = map_lfunction (visit context) def in
        let scope = Context.enter context in
        let group = Group.create ~recursive:false [{id; def}] in
        let context, _ = register scope context [group] in
        let body = visit context body |> Scope.bind scope in
        Llet (mode, kind, id, Lfunction def, body)
    | Lletrec (defs, body) ->
        let defs = List.map (fun rb -> { rb with def = map_lfunction (visit context) rb.def }) defs in
        let scope = Context.enter context in
        let context, procedures = register ~definitions:defs scope context (Group.components defs) in
        let body = visit context body |> Scope.bind scope in
        let defs =
          if List.exists (fun p -> !(p.Procedure.cloned) > 0) procedures then Group.drop_unused defs body
          else defs in
        if defs = [] then body else Lletrec (defs, body)
    | Llet (mode, kind, id, rhs, body) ->
        let rhs = visit context rhs in
        Llet (mode, kind, id, rhs, visit (Context.bind_value context id rhs) body)
    | Lapply ({ ap_func = Lvar id; ap_args; ap_inlined; _ } as call) when ap_inlined <> Never_inline ->
        let args = List.map (visit context) ap_args in
        let specialize_call context args proc =
          let open Sys_util.Option_syntax in
          let params = proc.Procedure.entry.def.params in
          if not (worth_cloning proc)
             || List.length args <> List.length params
          then None
          else
            let plan_group (group : Group.t) =
              if not (List.for_all (fun rb -> inline_allowed rb.def) group.members) then None
              else
                let proc = { proc with group } in
                let+ plan = Plan.choose context proc args in
                proc, plan
            in
            let complete = function
              | Some (_, plan) -> List.for_all2 (fun param arg ->
                  not (Plan.keeps plan param && Context.is_callback context arg)) params args
              | None -> false in
            let* proc, plan =
              let small = plan_group proc.group in
              if complete small then small
              else
                let large = Option.bind (Lazy.force proc.reachable) plan_group in
                if complete large || Option.is_none small then large else small in
            let* clone = find_clone proc plan in
            let args = Plan.arguments plan params args in
            let loop = match clone.definitions with
              | [{id; def}] when clone.recursive && !loop_budget > 0
                  && List.exists (fun id -> Ident.Set.mem id context.Context.references) clone.captures ->
                  (match Tail_loop.convert ~copy id def args clone.captures with
                   | Some loop ->
                       let cost = size loop in
                       if cost > !loop_budget then None
                       else (loop_budget := !loop_budget - cost; Some loop)
                   | None -> None)
              | _ -> None
            in
            match loop with
            | Some _ -> loop
            | None ->
                clone.used <- true;
                Some (apply_clone clone.entry args clone.captures call)
        in
        let specialize_literals proc =
          let scope = Context.enter context in
          let context, callbacks, named =
            List.fold_left (fun (context, callbacks, named) arg ->
              match arg with
              | Lfunction def when is_literal_callback def ->
                  let id, context = name_callback scope context def in
                  context, (id, def) :: callbacks, Lvar id :: named
              | arg -> context, callbacks, arg :: named)
              (context, [], []) args in
          Option.map (fun body -> bind_callbacks callbacks (Scope.bind scope body))
            (specialize_call context (List.rev named) proc)
        in
        Option.value ~default:(Lapply { call with ap_args = args })
          (Option.bind (Context.find context id) specialize_literals)
    | Lapply ({ ap_func; ap_args; ap_inlined; _ } as call) when ap_inlined <> Never_inline ->
        let args = List.map (visit context) ap_args in
        let default = Lapply { call with ap_func = visit context ap_func; ap_args = args } in
        Option.value ~default (expand_template context call args)
    | expr -> shallow_map (visit context) expr
  and expand_template context call args =
    let open Sys_util.Option_syntax in
    let known = function
      | Lfunction def -> is_literal_callback def
      | arg -> Context.is_callback context arg
    in
    if context.templates >= Template.max_depth || not (List.exists known args) then None
    else
      let* { Template.def; link } = template call.ap_func in
      let cost = size def.body in
      let arity = List.length def.params in
      let sites = max 1 (parameter_calls def.body) in
      let moved, growth = List.fold_left (fun (moved, growth) -> function
        | Lfunction callback when is_literal_callback callback ->
            let copy = size callback.body + List.length callback.params in
            moved + sites * copy, growth + (sites - 1) * copy
        | _ -> moved, growth) (cost, cost) args in
      if growth > !template_budget || List.compare_length_with args arity < 0 then None
      else
        let def = copy def in
        let direct, rest = List.take arity args, List.drop arity args in
        let scope = Context.enter context in
        let context = { context with templates = context.templates + 1 } in
        (* Arguments are evaluated from left to right, as [Anf] does. *)
        let bind (context, renamed, callbacks, values) (id, kind) arg =
          match arg with
          | Lfunction def when is_literal_callback def ->
              let callback, context = name_callback scope context def in
              context, Ident.Map.add id callback renamed, (callback, def) :: callbacks, values
          | Lvar source when kind = Pgenval ->
              context, Ident.Map.add id source renamed, callbacks, values
          | arg -> context, renamed, callbacks, (id, kind, arg) :: values
        in
        let rest_params = List.map (fun _ -> Ident.create_local "rest", Pgenval) rest in
        let state = context, Ident.Map.empty, [], [] in
        let state = List.fold_left2 bind state def.params direct in
        let context, renamed, callbacks, values = List.fold_left2 bind state rest_params rest in
        let rest = List.map (fun (id, _) ->
          Lvar (Option.value ~default:id (Ident.Map.find_opt id renamed))) rest_params in
        let body = apply_result rest call (rename renamed def.body) in
        let supplied = List.map fst callbacks @ List.filter_map (function
          | Lvar id as arg when known arg -> Some id
          | _ -> None) direct in
        (* The body and the callbacks move into the clone, which then costs
           nothing from the budget of the surrounding code. *)
        budget := !budget + moved;
        let body = Scope.bind scope (visit context body) in
        budget := max 0 (!budget - moved);
        if List.exists (fun id -> escapes id body) supplied then None
        else begin
          template_budget := !template_budget - growth;
          let body = List.fold_left (fun body (id, kind, arg) ->
            Llet (Strict, kind, id, arg, body)) body values in
          Some (link (bind_callbacks callbacks body))
        end
  in
  visit Context.empty code
