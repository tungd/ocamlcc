(* Perceus ARC dup / drop / reuse + zero-leak exception middle-end pass.

   Ownership contract:
   - Ordinary bindings and function parameters start owned. A borrowed
     entry leaves ownership with the caller, retaining on transfer. If
     suspension is possible the caller must shadow the backing reference.
   - Pure global functions ([has_closure = false]), tagged immediates
     ([int], [char], [unit]), and static string/const blocks never require
     retain or release.
   - Closure captured variables ([env]), closure self-references, and
     variables borrowed across [LetJoin] / [While] / [For] use BORROWED reads
     with 0 refcount overhead, retaining only on escape/transfer.
     [frame_borrowed] distinguishes same-frame borrows ([LetJoin]/[While]/[For])
     so exceptional unwinding drops them while never dropping caller captures.
   - Pointer-capable field/array loads retain in codegen unless an immutable
     projection is fused into a non-escaping read; overwrites release old slots.
   - [TryWith] / [Raise] / [CheckExn] / [Unwind] ensure every local owned
     value, [MutLet] slot, and open reuse token unwinds with zero leaks.
   - A [MutLet] slot is released exactly once, where it leaves scope: the
     function-exit [Halt], a [Raise] path, or a [StaticRaise] to a narrower
     handler. [Halt]s that flow into a [LetJoin] rhs / [While] / [For]
     continuation are not scope exits; [Scope.no_release_muts] defers those
     slots to the continuation that still owns them. *)

open Arc_analysis

module IntSet = Set.Make (Int)

type borrowed_entry = {
  worker : Ident.t;
  borrow : bool list;
}

type descent = Disabled | Discover | In_path of borrowed_entry

type borrow_plan =
  | Borrowed_app of Ident.t * (bool * Anf.atom) list
  | Borrowed_scalar_app of Ident.t * Anf.scalar_signature * (bool * Anf.scalar_arg) list

module Scope = struct
  type t = {
    owned : Ident.Set.t;
    borrowed : Ident.Set.t;
    frame_borrowed : Ident.Set.t;
    view_owners : Ident.Set.t Ident.Map.t;
    slot_snapshots : Ident.t Ident.Map.t;
    (* Owned values that die with the owners of the field they came from. *)
    loans : Ident.Set.t Ident.Map.t;
    imm : Ident.Set.t;
    muts : Ident.Set.t;
    (* These slots are still owned by the continuation after a join or loop. *)
    no_release_muts : Ident.Set.t;
  }

  let empty =
    { owned = Ident.Set.empty; borrowed = Ident.Set.empty;
      frame_borrowed = Ident.Set.empty; view_owners = Ident.Map.empty;
      slot_snapshots = Ident.Map.empty; loans = Ident.Map.empty; imm = Ident.Set.empty;
      muts = Ident.Set.empty; no_release_muts = Ident.Set.empty }
end

module Exn_frame = struct
  module Labels = Map.Make (Int)

  module Handler = struct
    type t = {
      owned : Ident.Set.t;
      live : Ident.Set.t;
      muts : Ident.Set.t;
    }
  end

  type t = {
    handlers : Handler.t Labels.t;
    try_owned : Ident.Set.t;
    try_muts : Ident.Set.t;
    try_depth : int;
    (* [Halt] at a join or loop exit still needs checks for its continuation. *)
    in_tail : bool;
    in_function : bool;
  }

  let root =
    { handlers = Labels.empty; try_owned = Ident.Set.empty;
      try_muts = Ident.Set.empty; try_depth = 0; in_tail = true;
      in_function = false }

  let function_root = { root with in_function = true }

  let handler label frame = Labels.find_opt label frame.handlers

  let with_handler label target frame =
    { frame with handlers = Labels.add label target frame.handlers }

  let non_tail frame = { frame with in_tail = false }

  let protect ~owned ~muts frame =
    { frame with try_owned = owned; try_muts = muts;
                 try_depth = frame.try_depth + 1; in_tail = false }
end

type state = {
  facts : Program_facts.t;
  scope : Scope.t;
  exn : Exn_frame.t;
  borrowed_entries : borrowed_entry Ident.Map.t;
  descent : descent;
  exported_workers : (Ident.t, borrowed_entry) Hashtbl.t;
  borrowed_params : (Ident.t, bool list) Hashtbl.t;
}

let is_borrowed (env : state) (id : Ident.t) : bool =
  Ident.Set.mem id env.scope.borrowed || Ident.Set.mem id env.scope.frame_borrowed
  || Ident.Map.mem id env.scope.view_owners

(* The false edge of ANF's conditional tests for the tagged zero, even
   when the scrutinee may be a constructor block on the other edge. *)
let false_edge env = function
  | Anf.Var id -> { env with scope = { env.scope with imm = Ident.Set.add id env.scope.imm } }
  | _ -> env

let has_no_owner env id =
  Ident.Set.mem id env.scope.imm || Ident.Set.mem id env.facts.pure

let is_imm_atom env = atom_is_imm ~pure:env.facts.pure env.scope.imm

let is_imm_cexpr env = cexpr_is_imm ~pure:env.facts.pure ~imm_funs:env.facts.imm_funs env.scope.imm

let handler_immediates env =
  Arc_analysis.handler_immediates ~typed_imm:env.facts.typed_imm ~pure:env.facts.pure
    ~imm_funs:env.facts.imm_funs env.scope.imm

let mutlet_is_imm env =
  Arc_analysis.mutlet_is_imm ~typed_imm:env.facts.typed_imm ~pure:env.facts.pure
    ~imm_funs:env.facts.imm_funs env.scope.imm

let specialize_ownership env = function
  | Anf.MakeBlock (tag, Scan_if_managed, args) when List.for_all (is_imm_atom env) args ->
      Anf.MakeBlock (tag, Scan_none, args)
  | Anf.Assign (slot, rhs) when Ident.Set.mem slot env.scope.imm -> Anf.AssignImm (slot, rhs)
  | ce -> ce

let borrowed_flags env id =
  Option.map (fun entry -> entry.borrow) (Ident.Map.find_opt id env.borrowed_entries)

let export_borrow env id =
  Ident.Set.mem id env.facts.exported && not (Ident.Set.mem id env.facts.yielding)

let add_borrowed_entry env id borrow =
  let worker = Ident.create_local (Ident.name id ^ "_borrowed") in
  let entry = { worker; borrow } in
  Hashtbl.replace env.borrowed_params worker borrow;
  if export_borrow env id then Hashtbl.replace env.exported_workers id entry;
  let facts = Program_facts.with_worker ~original:id ~worker ~arity:(List.length borrow) env.facts in
  worker,
  { env with facts; borrowed_entries = Ident.Map.add id entry env.borrowed_entries }

let can_borrow_arguments env =
  Arc_views.can_borrow_arguments ~is_immediate:(is_imm_atom env)
    ~is_borrowed:(is_borrowed env)

let can_use_entry env live entry args =
  if not (Ident.Set.mem entry.worker env.facts.yielding) then
    can_borrow_arguments env live entry.borrow args
  else
    (* emit_shadowed_call covers exactly these two kinds of local owners.
       Never lend a mutable projection or a borrow from another frame. *)
    match args with
    | [Anf.Var id] when not (has_no_owner env id) && not (Ident.Map.mem id env.scope.loans) ->
        Ident.Set.mem id env.scope.frame_borrowed ||
        (Ident.Set.mem id env.scope.owned && Ident.Set.mem id live)
    | _ -> false

let borrowed_call env live = function
  | Anf.App (Var fn, args) -> (
      match Ident.Map.find_opt fn env.borrowed_entries with
      | Some entry when can_use_entry env live entry args ->
          Some (Borrowed_app (entry.worker, List.combine entry.borrow args))
      | _ -> None)
  | Anf.ScalarApp (fn, sig_, sargs) -> (
      match Ident.Map.find_opt fn env.borrowed_entries with
      | Some entry ->
          let boxed = List.map (function Anf.Boxed_arg a -> a | Scalar_arg _ -> Anf.Unit) sargs in
          if can_use_entry env live entry boxed then
            Some (Borrowed_scalar_app (entry.worker, sig_, List.combine entry.borrow sargs))
          else None
      | None -> None)
  | _ -> None

let select_imported_entry env live = function
  | Anf.DirectApp (({ borrowed_entry = Some (_, flags); _ } as target), args)
    when not (can_borrow_arguments env live flags args) ->
      Anf.DirectApp ({ target with borrowed_entry = None }, args)
  | ce -> ce

let rec restore_borrowed pairs consumed =
  match pairs, consumed with
  | [], [] -> []
  | (true, a) :: rest, _ -> a :: restore_borrowed rest consumed
  | (false, _) :: rest, a :: remaining -> a :: restore_borrowed rest remaining
  | _ -> assert false

let rec restore_borrowed_scalar pairs consumed =
  match pairs, consumed with
  | [], [] -> []
  | (_, (Anf.Scalar_arg _ as s)) :: rest, _ -> s :: restore_borrowed_scalar rest consumed
  | (true, Anf.Boxed_arg a) :: rest, _ -> Anf.Boxed_arg a :: restore_borrowed_scalar rest consumed
  | (false, Anf.Boxed_arg _) :: rest, a :: remaining ->
      Anf.Boxed_arg a :: restore_borrowed_scalar rest remaining
  | _ -> assert false

let rec restore_scalar_boxed sargs consumed =
  match sargs, consumed with
  | [], [] -> []
  | (Anf.Scalar_arg _ as s) :: rest, _ -> s :: restore_scalar_boxed rest consumed
  | Anf.Boxed_arg _ :: rest, a :: remaining -> Anf.Boxed_arg a :: restore_scalar_boxed rest remaining
  | _ -> assert false

let is_yielding_ce env = call_can_suspend env.facts.known_funs env.facts.yielding

let ce_may_raise env =
  operation_can_raise ~finalizers:true env.facts.known_funs env.facts.raising

let exception_check env ce =
  (* Dispatch itself already sits behind the due check. The sticky guard
     saves a TLS read at callers of functions whose only exception source
     is an automatic poll, including one that drained the registry. *)
  match ce with
  | Anf.PollFinalizers | Ccall ("ocamlcc_poll_finalizers", []) -> Anf.May_raise
  | _ when operation_can_raise ~finalizers:false env.facts.known_funs env.facts.ordinary_raising ce ->
      May_raise
  | _ -> Finalizer_raise
let can_raise env = can_raise_with (ce_may_raise env)

let include_try_owners env expr live =
  if can_raise env expr then Ident.Set.union live env.exn.try_owned else live

let reachable_raises expr =
  let rec collect acc = function
    | Anf.StaticRaise (id, _) -> IntSet.add id acc
    | StaticCatch (body, id, _, handler, _) ->
        let body_raises = IntSet.remove id (collect IntSet.empty body) in
        collect (IntSet.union acc body_raises) handler
    | expr -> Anf.fold_children collect acc expr
  in
  collect IntSet.empty expr

let handler_live_vars (env : state) (e : Anf.aexpr) : Ident.Set.t =
  let ids = reachable_raises e in
  IntSet.fold
    (fun id acc ->
      match Exn_frame.handler id env.exn with
      | Some handler -> Ident.Set.union acc handler.owned
      | None -> acc)
    ids Ident.Set.empty

let keep_view_owners env vars =
  let add_owners lent =
    if Ident.Map.is_empty lent then Fun.id
    else
      Ident.Set.fold (fun id live ->
        match Ident.Map.find_opt id lent with
        | Some owners -> Ident.Set.union owners live
        | None -> live) vars in
  add_owners env.scope.view_owners (add_owners env.scope.loans vars)

let is_loan env = function
  | Anf.Var id -> Ident.Map.mem id env.scope.loans
  | _ -> false

let live_with_handlers (env : state) (e : Anf.aexpr) : Ident.Set.t =
  keep_view_owners env (Ident.Set.union (Anf.free_vars e) (handler_live_vars env e))

(* A directly owned record can lend its immutable fields. Keep the load at
   its original point and let prepare_consumed retain the value only on a
   path that takes ownership. Keep a record already needed later, or
   defer choosing between children until a branch. Straight-line sibling
   projections alone should not keep a record across a rebuilding call. *)
let can_lend_field env id owner body =
  let rec after_projections = function
    | Anf.Let (_, (Field _ | FloatField _), next) -> after_projections next
    | expr -> expr
  in
  let rec selected = function
    | Anf.Let (_, _, next) -> selected next
    (* When the child is itself the next matched node, releasing it
       separately can supply a second reuse token for a reconstruction. *)
    | If (test, yes, no) when not (Ident.Set.mem id (atom_vars test)) ->
        Ident.Set.mem id (Anf.free_vars yes) <> Ident.Set.mem id (Anf.free_vars no)
    | _ -> false
  in
  match owner with
  | Anf.Var base when Ident.Set.mem base env.scope.borrowed -> true
  | Anf.Var base when Ident.Set.mem base env.scope.owned ->
      let next = after_projections body in
      Ident.Set.mem base (live_with_handlers env next) || selected next
  | _ -> false

let rec emit_drops_list env (vars : Ident.t list) (cont : Anf.aexpr) : Anf.aexpr =
  match vars with
  | [] -> cont
  (* The field still refers to a loan, so its storage is never free here. *)
  | v :: rest when is_loan env (Var v) -> Anf.Release (v, emit_drops_list env rest cont)
  | v :: rest -> (
      let tok = Ident.create_local "reuse" in
      match Arc_views.inject_reuse tok cont with
      | Some cont' ->
          emit_drops_list env rest (Anf.DropReuse (v, tok, cont'))
      | None -> Anf.Release (v, emit_drops_list env rest cont))

let emit_drops (env : state) (vars : Ident.Set.t) (cont : Anf.aexpr) : Anf.aexpr =
  let to_drop =
    Ident.Set.filter
      (fun v -> not (has_no_owner env v))
      vars
    |> Ident.Set.elements
  in
  emit_drops_list env to_drop cont

let emit_plain_drops (env : state) (vars : Ident.Set.t) (cont : Anf.aexpr) :
    Anf.aexpr =
  Ident.Set.fold
    (fun v acc ->
      if has_no_owner env v then acc
      else Anf.Release (v, acc))
    vars cont

let emit_mut_releases (muts : Ident.Set.t) (cont : Anf.aexpr) : Anf.aexpr =
  Ident.Set.fold (fun m acc -> Anf.ReleaseMut (m, acc)) muts cont

let prepare_consumed (env : state) ~(borrowed_also : Ident.Set.t)
    ~(live_after : Ident.Set.t) (atoms : Anf.atom list)
    (k : Ident.Set.t -> Anf.atom list -> Anf.aexpr) : Anf.aexpr =
  let counts : (Ident.t, int) Hashtbl.t = Hashtbl.create 8 in
  let mat_binds = ref [] in
  let atoms' =
    List.map
      (fun (a : Anf.atom) ->
        match a with
        | MutVar _ | BorrowedField _ | ModuleSlot _ ->
            let tmp = Ident.create_local "mval" in
            mat_binds := (tmp, a) :: !mat_binds;
            Anf.Var tmp
        | Var id ->
            if not (has_no_owner env id) then
              Hashtbl.replace counts id
                (1 + Option.value ~default:0 (Hashtbl.find_opt counts id));
            a
        | _ -> a)
      atoms
  in
  let retains = ref [] in
  let next_owned = ref env.scope.owned in
  Hashtbl.iter
    (fun id n ->
      let still_alive =
        is_borrowed env id
        || Ident.Set.mem id live_after
        || Ident.Set.mem id borrowed_also
      in
      let n_retains =
        if still_alive then n
        else begin
          next_owned := Ident.Set.remove id !next_owned;
          n - 1
        end
      in
      for _ = 1 to n_retains do
        retains := id :: !retains
      done)
    counts;
  let body = k !next_owned atoms' in
  let body =
    List.fold_left (fun acc id -> Anf.Retain (id, acc)) body !retains
  in
  List.fold_left
    (fun acc (tmp, source) ->
      let next = if is_imm_atom env source then acc else Anf.Retain (tmp, acc) in
      Anf.Let (tmp, Atom source, next))
    body !mat_binds

let unwind_cleanup (env : state) (live_vars : Ident.Set.t)
    (live_muts : Ident.Set.t) : Anf.aexpr =
  let all_vars = Ident.Set.union live_vars env.scope.frame_borrowed in
  let drop_vars = Ident.Set.diff all_vars env.exn.try_owned in
  let drop_muts = Ident.Set.diff live_muts env.exn.try_muts in
  emit_plain_drops env drop_vars (emit_mut_releases drop_muts Anf.Unwind)

let is_imm_atom_lit = function
  | Anf.Var _ | Int _ | Char _ | Unit -> true
  | _ -> false

let is_pure_nonfaulting_ce = function
  | Anf.Atom a -> is_imm_atom_lit a
  | Binop ((Add | Sub | Mul | And | Or | Xor | Lsl | Lsr | Asr
           | Cmp _ | Compare_ints | Isout), a, b)
  | IntSelect (_, a, b) -> is_imm_atom_lit a && is_imm_atom_lit b
  | Unop ((Neg | Not | Offset _ | Isint), a)
  | FloatOfInt a
  | IntegerOfInt (_, a) -> is_imm_atom_lit a
  | FloatBinop (_, Raw_scalar _, Raw_scalar _)
  | FloatSign (_, Raw_scalar _)
  | FloatCompare (_, Raw_scalar _, Raw_scalar _)
  | IntOfFloat (Raw_scalar _)
  | IntOfInteger (_, Raw_scalar _)
  | IntegerNeg (_, Raw_scalar _)
  | IntegerConvert (_, _, Raw_scalar _)
  | IntegerBinop (_, (Add_int | Sub_int | Mul_int | And_int | Or_int | Xor_int),
                  Raw_scalar _, Raw_scalar _)
  | IntegerCompare (_, _, Raw_scalar _, Raw_scalar _) -> true
  | IntegerShift (_, _, Raw_scalar _, a) -> is_imm_atom_lit a
  | _ -> false

let rec is_pure_nonfaulting_tail = function
  | Anf.Halt a -> is_imm_atom_lit a
  | HaltScalar _ -> true
  | Let (_, ce, next) -> is_pure_nonfaulting_ce ce && is_pure_nonfaulting_tail next
  | _ -> false

let emit_shadowed_call (env : state) ~(ce : Anf.cexpr) ~(ce_may_raise : bool)
    ~(is_pure_tail : bool) ~(rem_after_before : Ident.Set.t)
    ~(body_cont : Anf.aexpr) (make_let : Anf.aexpr -> Anf.aexpr) : Anf.aexpr =
  let can_suspend = is_yielding_ce env ce && not is_pure_tail in
  let svars, smuts =
    if can_suspend then
      let vs =
        Ident.Set.union rem_after_before env.scope.frame_borrowed
        |> Ident.Set.filter (fun v ->
               not (has_no_owner env v))
        |> Ident.Set.elements
      in
      (vs, Ident.Set.elements env.scope.muts)
    else ([], [])
  in
  let n_shadow = List.length svars + List.length smuts in
  let wrap_pop k =
    if can_suspend then Anf.ShadowPop (n_shadow, 0, k) else k
  in
  let after_ce =
    if ce_may_raise && not is_pure_tail then
      let exn_kind = exception_check env ce in
      let on_err = unwind_cleanup env rem_after_before env.scope.muts in
      if exn_kind = Anf.Finalizer_raise && env.exn.in_function && env.exn.in_tail
         && env.exn.try_depth = 0 && not can_suspend && on_err = Anf.Unwind
         && is_pure_nonfaulting_tail body_cont
      then body_cont
      else Anf.CheckExn (exn_kind, wrap_pop on_err, wrap_pop body_cont)
    else wrap_pop body_cont
  in
  let inner = make_let after_ce in
  if can_suspend then Anf.ShadowPush (svars, smuts, [], inner) else inner

module Binding = struct
  type t = Value | Mutable of { immediate : bool }
end

let capture_ids env ~exclude (lf : Anf.lfunction) =
  Anf.parameter_free_vars lf
  |> Ident.Set.filter (fun id -> not (Ident.Set.mem id exclude || Ident.Set.mem id env.facts.pure))
  |> Ident.Set.elements

(* Keep the recursive dispatcher's frame small when the compiler builds itself.
   Parser-generated ANF can contain hundreds of nested static catches. *)
let rec transform_aexpr (env : state) (e : Anf.aexpr) : Anf.aexpr =
  match e with
  | Halt a -> transform_halt env a
  | HaltScalar _ ->
      let cont = emit_mut_releases (Ident.Set.diff env.scope.muts env.scope.no_release_muts) e in
      emit_drops env env.scope.owned cont
  | Raise (kind, site, a) -> transform_raise env kind site a
  | Unwind | CheckExn _ | Retain _ | Release _ | ReleaseMut _
  | DropReuse _ | FreeReuse _ | ShadowPush _ | ShadowPop _ ->
      e
  | Let (id, Fun lf, body) -> transform_fun_binding env id lf body
  | Let (id, (Field (index, ((Immutable_field | Mutable_field) as kind),
                     ((Var _ | BorrowedField _) as owner)) as ce), body) -> (
      (* A field of a loan can change as soon as the loan can. *)
      let stable = kind = Immutable_field && not (is_loan env owner) in
      match Arc_views.fuse_field_read ~can_borrow:(can_borrow_arguments env)
        ~borrowed_flags:(borrowed_flags env) ~yielding:env.facts.yielding
        ~is_owned:(fun id -> Ident.Set.mem id env.scope.owned) ~stable id index owner body with
      | Some fused when stable -> transform_aexpr env fused
      | Some _ ->
          let owners = keep_view_owners env (atom_vars owner) in
          let loans = Ident.Map.add id owners env.scope.loans in
          transform_binding { env with scope = { env.scope with loans } } Binding.Value id
            (Anf.Field (index, Loaned_field, owner)) body
      | None when stable && (can_lend_field env id owner body ||
                             Arc_views.field_is_read_only_in_loop id body) ->
          transform_view env id (Anf.BorrowedField (index, owner)) body
      | None -> transform_binding env Binding.Value id ce body)
  | Let (id, Atom ((MutVar slot | BorrowedField (_, MutVar slot)) as source), body)
    when Ident.Set.mem slot env.scope.muts && Arc_views.read_only_slot_snapshot slot id body ->
      transform_view env id source body
  | Let (id, Ccall ("caml_compare", [Var x; Var y]), Halt (Var r)) when Ident.same id r ->
      transform_compare env id x y
  | Let (id, ce, body) -> transform_binding env Binding.Value id ce body
  | MutLet (id, ce, body) ->
      let immediate = mutlet_is_imm env id ce body in
      transform_binding env (Binding.Mutable { immediate }) id ce body
  | LetJoin (id, rhs, body) -> (
      match Arc_views.mutable_slot_result env.scope.slot_snapshots rhs with
      | Some (slot, field, rhs)
        when Ident.Set.mem slot env.scope.muts && Arc_views.read_only_slot_snapshot slot id body ->
          let ignored = Ident.create_local "slot_join" in
          let source = match field with
            | None -> Anf.MutVar slot
            | Some index -> Anf.BorrowedField (index, MutVar slot) in
          transform_join env ignored rhs (Anf.Let (id, Atom source, body))
      | _ -> transform_join env id rhs body)
  | LetRec (bindings, body) -> transform_recursive_group env bindings body
  | If (cond, th, el) ->
      let th' = transform_branch env th in
      let el' = transform_branch (false_edge env cond) el in
      If (cond, th', el')
  | ScalarIf (rep, cond, th, el) ->
      let th' = transform_branch env th in
      let el' = transform_branch (false_edge env cond) el in
      ScalarIf (rep, cond, th', el')
  | Switch (scrut, sw) ->
      let consts' = Anf.map_arms (transform_branch env) sw.consts in
      let blocks' = Anf.map_arms (transform_branch env) sw.blocks in
      let fail' = Option.map (transform_branch env) sw.fail in
      Switch (scrut, { sw with consts = consts'; blocks = blocks'; fail = fail' })
  | StringSwitch (scrut, cases, fail) ->
      let cases' = Anf.map_arms (transform_branch env) cases in
      let fail' = Option.map (transform_branch env) fail in
      StringSwitch (scrut, cases', fail')
  | StaticCatch (body, hid, binders, handler, result_rep) -> transform_static_catch env body hid binders handler result_rep
  | StaticRaise (hid, args) -> transform_static_raise env hid args
  | TryWith (body, exn_id, handler) -> transform_try_with env body exn_id handler
  | While (cond, body) -> transform_while env cond body
  | For (idx, s, e, dir, body) -> transform_for env idx s e dir body

and[@inline never] transform_compare env id x y =
  (* First-class [compare] often receives two tagged keys. In that
     branch neither argument needs releasing and comparison cannot
     raise. Keep the ordinary path for mixed values and heap objects. *)
  let slow = transform_binding env Binding.Value id
      (Ccall ("caml_compare", [Var x; Var y])) (Halt (Var id)) in
  let imm = Ident.Set.add x (Ident.Set.add y env.scope.imm) in
  let result = Ident.create_local "order" in
  let fast = transform_binding {env with scope = {env.scope with imm}}
      Binding.Value result (Binop (Compare_ints, Var x, Var y)) (Halt (Var result)) in
  let left = Ident.create_local "left_int" and right = Ident.create_local "right_int"
  and both = Ident.create_local "both_int" in
  Let (left, Unop (Isint, Var x),
    Let (right, Unop (Isint, Var y),
      Let (both, Binop (And, Var left, Var right), If (Var both, fast, slow))))

and[@inline never] transform_halt env a =
  prepare_consumed env ~borrowed_also:Ident.Set.empty
    ~live_after:Ident.Set.empty [ a ] (fun remaining_owned atoms' ->
      let a' = match atoms' with [ x ] -> x | _ -> assert false in
      let cont = Anf.Halt a' in
      (* A [Halt] may flow into a join point or loop exit instead of
         leaving the function; only release mutables that really leave
         scope here (muts introduced inside this region). *)
      let cont =
        emit_mut_releases
          (Ident.Set.diff env.scope.muts env.scope.no_release_muts)
          cont
      in
      emit_drops env remaining_owned cont)

and[@inline never] transform_raise env kind site a =
  prepare_consumed env ~borrowed_also:Ident.Set.empty
    ~live_after:env.exn.try_owned [ a ] (fun remaining_owned atoms' ->
      let a' = match atoms' with [ x ] -> x | _ -> assert false in
      let drop_vars =
        Ident.Set.diff
          (Ident.Set.union remaining_owned env.scope.frame_borrowed)
          env.exn.try_owned
      in
      let drop_muts = Ident.Set.diff env.scope.muts env.exn.try_muts in
      emit_plain_drops env drop_vars
        (emit_mut_releases drop_muts (Anf.Raise (kind, site, a'))))

and[@inline never] transform_fun_binding env id lf body =
  if Ident.Set.mem id env.facts.pure then
    let lf' = transform_fun env ~self_id:None ~has_closure:false lf in
    let borrowed_params =
      if Ident.Set.mem id env.facts.yielding then local_record_parameter lf
      else read_only_parameters ~borrowed:(borrowed_flags env) lf
    in
    let body' =
      if Ident.Set.is_empty borrowed_params then transform_aexpr env body
      else
        let worker, env_body = add_borrowed_entry env id (borrow_flags lf borrowed_params) in
        let body' = transform_aexpr env_body body in
        let exported = export_borrow env id in
        if exported || Ident.Set.mem worker (Anf.free_vars body') then
          let worker_def =
            transform_fun env ~self_id:None ~has_closure:false
              ~borrowed_params { lf with private_entry = not exported }
          in
          Let (worker, Fun worker_def, body')
        else body'
    in
    Let (id, Fun lf', body')
  else
    let cap_atoms = capture_ids env ~exclude:Ident.Set.empty lf |> List.map (fun id -> Anf.Var id) in
    let lf' = transform_fun env ~self_id:None ~has_closure:true lf in
    transform_closure_alloc env ~binders:(Ident.Set.singleton id) cap_atoms body
      (fun rest -> Anf.Let (id, Fun lf', rest))

and[@inline never] transform_recursive_group env bindings body =
  let rec_ids =
    List.fold_left
      (fun s (rb : Anf.rec_binding) -> Ident.Set.add rb.id s)
      Ident.Set.empty bindings
  in
  let all_pure =
    List.for_all
      (fun (rb : Anf.rec_binding) -> Ident.Set.mem rb.id env.facts.pure)
      bindings
  in
  let captures = if all_pure then [] else
    List.concat_map (fun (rb : Anf.rec_binding) -> capture_ids env ~exclude:rec_ids rb.def) bindings
  in
  let args = List.map (fun id -> Anf.Var id) captures in
  let closure bindings =
    if all_pure then Anf.LetRec (bindings, transform_aexpr env body)
    else transform_closure_alloc env ~binders:rec_ids args body
        (fun rest -> Anf.LetRec (bindings, rest))
  in
  let descent =
    match env.descent, bindings with
    | Discover, [rb] when not all_pure ||
                (Ident.Set.mem rb.id env.facts.yielding && List.length rb.def.params > 1) ->
        let captures = List.map (fun id ->
          id, (if has_no_owner env id then Lambda.Pintval else Pgenval)) captures in
        Descent.plan ~captures rb
    | _ -> None
  in
  match descent with
  | None when all_pure -> transform_pure_group env bindings body
  | None ->
      closure (List.map (fun (rb : Anf.rec_binding) ->
        { rb with def = transform_fun env ~self_id:(Some rb.id) ~has_closure:true rb.def })
        bindings)
  | Some { worker = path; borrowed; entry } ->
      let borrow = borrow_flags path.def borrowed in
      Hashtbl.replace env.borrowed_params path.id borrow;
      let facts = Program_facts.with_worker ~original:entry.id ~worker:path.id
          ~arity:(List.length borrow) env.facts in
      let local = { env with facts; descent = In_path { worker = path.id; borrow } } in
      let def = transform_fun local ~self_id:(Some path.id) ~has_closure:false
          ~borrowed_params:borrowed path.def in
      (* Shadow the owning entry's closure and roots if the worker can
         suspend, and run the ordinary ARC cleanup on either return path. *)
      let wrapper = transform_fun local ~self_id:(Some entry.id) ~has_closure:(not all_pure)
          entry.def in
      Anf.LetRec ([{ path with def }], closure [{ entry with def = wrapper }])

and transform_closure_alloc env ~binders captures body emit_closure =
  let base_live = Ident.Set.diff (live_with_handlers env body) binders in
  let live_after = include_try_owners env body base_live in
  prepare_consumed env ~borrowed_also:Ident.Set.empty ~live_after captures
    (fun remaining_owned _ ->
      let dead = Ident.Set.diff remaining_owned live_after in
      let owned = Ident.Set.union binders (Ident.Set.diff remaining_owned dead) in
      let body = transform_aexpr { env with scope = { env.scope with owned } } body in
      emit_drops env dead (emit_closure body))

and[@inline never] transform_static_catch env body hid binders handler result_rep =
  let immediate = handler_immediates env hid binders body in
  let base_fh =
    List.fold_left
      (fun s b -> Ident.Set.remove b s)
      (live_with_handlers env handler)
      binders
  in
  let fv_handler = include_try_owners env handler base_fh in
  let handler_owned = Ident.Set.inter env.scope.owned fv_handler in
  let handler_owned_list =
    List.fold_left
      (fun acc b -> if Ident.Set.mem b immediate then acc else Ident.Set.add b acc)
      handler_owned binders
  in
  let target_live = Ident.Set.union handler_owned env.scope.frame_borrowed in
  let target =
    { Exn_frame.Handler.owned = handler_owned;
      live = target_live; muts = env.scope.muts }
  in
  let exn = Exn_frame.with_handler hid target env.exn in
  let body' = transform_aexpr { env with exn } body in
  let handler' =
    transform_aexpr
      { env with
        scope = { env.scope with
          owned = handler_owned_list;
          imm = Ident.Set.union (Ident.Set.diff env.scope.imm (Ident.Set.of_list binders)) immediate } }
      handler
  in
  StaticCatch (body', hid, binders, handler', result_rep)

and[@inline never] transform_static_raise env hid args =
  let target_owned, target_live, target_muts =
    match Exn_frame.handler hid env.exn with
    | Some { owned; live; muts } -> owned, live, muts
    | None -> (Ident.Set.empty, env.scope.frame_borrowed, env.scope.muts)
  in
  prepare_consumed env ~borrowed_also:Ident.Set.empty
    ~live_after:target_owned args (fun remaining_owned args' ->
      let dead_vars =
        Ident.Set.diff
          (Ident.Set.union remaining_owned env.scope.frame_borrowed)
          target_live
      in
      let dead_muts = Ident.Set.diff env.scope.muts target_muts in
      emit_drops env dead_vars
        (emit_mut_releases dead_muts (StaticRaise (hid, args'))))

and[@inline never] transform_try_with env body exn_id handler =
  let fv_handler =
    Ident.Set.remove exn_id (include_try_owners env handler (live_with_handlers env handler))
  in
  let catch_owned = Ident.Set.inter env.scope.owned fv_handler in
  let body_env =
    { env with exn = Exn_frame.protect
        ~owned:(Ident.Set.union catch_owned env.scope.frame_borrowed)
        ~muts:env.scope.muts env.exn }
  in
  let body' = transform_aexpr body_env body in
  let handler_env =
    { env with scope = { env.scope with owned = Ident.Set.add exn_id catch_owned } }
  in
  let handler' = transform_aexpr handler_env handler in
  TryWith (body', exn_id, handler')

and[@inline never] transform_loop env ~label ~imm (emit_loop : state -> Anf.aexpr) =
  let loop_env =
    { env with
      scope = { env.scope with
        owned = Ident.Set.empty;
        frame_borrowed = Ident.Set.union env.scope.frame_borrowed env.scope.owned;
        imm;
        no_release_muts = env.scope.muts };
      exn = Exn_frame.non_tail env.exn }
  in
  let loop = emit_loop loop_env in
  if Ident.Set.is_empty env.scope.owned && Ident.Set.is_empty env.scope.muts then loop
  else
    let u = Ident.create_local label in
    let dead_muts = Ident.Set.diff env.scope.muts env.scope.no_release_muts in
    let cont = emit_drops env env.scope.owned (emit_mut_releases dead_muts (Halt (Var u))) in
    LetJoin (u, loop, cont)

and transform_while env cond body =
  transform_loop env ~label:"wend" ~imm:env.scope.imm (fun region ->
    let cond = transform_aexpr region cond in
    While (cond, transform_aexpr region body))

and transform_for env idx start stop dir body =
  let imm = Ident.Set.add idx env.scope.imm in
  transform_loop env ~label:"fend" ~imm (fun region ->
    For (idx, start, stop, dir, transform_aexpr region body))

and transform_view env id source body =
  let owners = keep_view_owners env (atom_vars source) in
  (* Only a direct, checked snapshot represents the complete slot value.
     The view check ensures any use of this alias precedes an overwrite. *)
  let slot_snapshots =
    match source with
    | Anf.MutVar slot -> Ident.Map.add id slot env.scope.slot_snapshots
    | _ -> env.scope.slot_snapshots in
  let env =
    { env with
      scope = { env.scope with
        view_owners = Ident.Map.add id owners env.scope.view_owners;
        slot_snapshots } } in
  let live = Ident.Set.union owners (live_with_handlers env body) in
  let live = include_try_owners env body live in
  let dead = Ident.Set.diff env.scope.owned live in
  let body = transform_aexpr { env with scope = { env.scope with owned = Ident.Set.diff env.scope.owned dead } } body in
  emit_drops env dead (Let (id, Atom source, body))

and transform_join env id rhs body : Anf.aexpr =
  let base_live_body = Ident.Set.remove id (live_with_handlers env body) in
  let live_body_only = include_try_owners env body base_live_body in
  let live_rhs = include_try_owners env rhs (live_with_handlers env rhs) in
  let shared = Ident.Set.inter env.scope.owned live_body_only in
  let owned_rhs_only = Ident.Set.diff env.scope.owned live_body_only in
  let dead_before = Ident.Set.diff owned_rhs_only live_rhs in
  let owned_for_rhs = Ident.Set.diff owned_rhs_only dead_before in
  let env_rhs =
    { env with
      scope = { env.scope with
        owned = owned_for_rhs;
        frame_borrowed = Ident.Set.union env.scope.frame_borrowed shared;
        no_release_muts = env.scope.muts };
      exn = Exn_frame.non_tail env.exn }
  in
  let rhs' = transform_aexpr env_rhs rhs in
  let imm =
    if Ident.Set.mem id env.facts.typed_imm || Anf.returns_scalar rhs
       || aexpr_returns_imm ~typed_imm:env.facts.typed_imm ~pure:env.facts.pure ~imm_funs:env.facts.imm_funs env.scope.imm rhs
    then Ident.Set.add id env.scope.imm
    else Ident.Set.remove id env.scope.imm
  in
  let env_body = { env with scope = { env.scope with owned = Ident.Set.add id shared; imm } } in
  let body' = transform_aexpr env_body body in
  emit_drops env dead_before (LetJoin (id, rhs', body'))

and[@inline never] transform_binding env (binding : Binding.t) id ce body =
  let ce = specialize_ownership env ce in
  let ce_may_raise = ce_may_raise env ce in
  let base_live_body = Ident.Set.remove id (live_with_handlers env body) in
  let tail_result =
    binding = Value && env.exn.in_tail && env.exn.try_depth = 0
    && Ident.Set.is_empty env.scope.frame_borrowed
    && Ident.Set.is_empty env.scope.muts
    && (match body with Halt (Var v) | HaltScalar v -> Ident.same id v | _ -> false)
  in
  (* A view owned by this frame would require a drop after a borrowed call.
     Use the consuming entry so ARC can transfer or drop every owner first. *)
  let can_forward_borrow flags args =
    not tail_result
    || not (List.exists2 (fun borrow arg ->
         borrow && not (is_imm_atom env arg)
         && not (Ident.Set.disjoint env.scope.owned
                   (keep_view_owners env (atom_vars arg)))) flags args)
  in
  let ce = match select_imported_entry env base_live_body ce with
    | DirectApp (({ borrowed_entry = Some (_, flags); _ } as target), args)
      when not (can_forward_borrow flags args) ->
        Anf.DirectApp ({ target with borrowed_entry = None }, args)
    | ce -> ce
  in
  let borrow =
    match binding, env.descent, ce with
    | Mutable _, _, _ -> None
    | Value, In_path entry, Anf.App (Var id, args) when Ident.same id entry.worker ->
        (* Only the owning wrapper and the checked immutable projections
           invoke this private entry. Never fall back to a consuming call. *)
        Some (Borrowed_app (id, List.combine entry.borrow args))
    | Value, _, _ ->
        Option.bind (borrowed_call env base_live_body ce) (fun plan ->
          let flags, args = match plan with
            | Borrowed_app (_, pairs) -> List.split pairs
            | Borrowed_scalar_app (_, _, pairs) ->
                let flags, sargs = List.split pairs in
                flags, List.map (function Anf.Boxed_arg a -> a | Scalar_arg _ -> Anf.Unit) sargs
          in
          if can_forward_borrow flags args then Some plan else None)
  in
  let borrowed_in_ce, consumed_in_ce, rebuild =
    match borrow with
    | None ->
        let borrowed, consumed = atom_operands ce in
        borrowed, consumed, rebuild_cexpr ce
    | Some (Borrowed_app (worker, pairs)) ->
        let borrowed, consumed = List.partition_map
            (function true, a -> Either.Left a | false, a -> Either.Right a) pairs in
        let rebuild consumed = Anf.App (Var worker, restore_borrowed pairs consumed) in
        atoms_vars borrowed, consumed, rebuild
    | Some (Borrowed_scalar_app (worker, sig_, pairs)) ->
        let borrowed, consumed = List.partition_map (function
          | true, Anf.Boxed_arg a -> Either.Left [a]
          | _, Anf.Scalar_arg (_, Boxed_scalar a) -> Either.Left [a]
          | _, Anf.Scalar_arg (_, Raw_scalar _) -> Either.Left []
          | false, Anf.Boxed_arg a -> Either.Right a) pairs in
        let borrowed = List.concat borrowed in
        let rebuild atoms' = match atoms' with
          | fn_atom :: rest ->
              let fn' = match fn_atom with Anf.Var v -> v | _ -> worker in
              Anf.ScalarApp (fn', sig_, restore_borrowed_scalar pairs rest)
          | [] -> assert false
        in
        atoms_vars borrowed, Anf.Var worker :: consumed, rebuild
  in
  let borrowed_in_ce = keep_view_owners env borrowed_in_ce in
  let live_for_body = include_try_owners env body base_live_body in
  let live_after = Ident.Set.union live_for_body borrowed_in_ce in
  let live_after = if ce_may_raise then Ident.Set.union live_after env.exn.try_owned else live_after in
  prepare_consumed env ~borrowed_also:borrowed_in_ce ~live_after
    consumed_in_ce (fun remaining_owned atoms' ->
      let ce' = rebuild atoms' in
      let dead_before = Ident.Set.diff remaining_owned live_after in
      let rem_after_before = Ident.Set.diff remaining_owned dead_before in
      let dead_after = Ident.Set.diff rem_after_before live_for_body in
      let owned = Ident.Set.diff rem_after_before dead_after in
      let scope, make_let =
        match binding with
        | Value ->
            let immediate = Ident.Set.mem id env.facts.typed_imm || is_imm_cexpr env ce in
            { env.scope with owned = Ident.Set.add id owned;
                             imm = set_imm env.scope.imm id immediate },
            (fun next -> Anf.Let (id, ce', next))
        | Mutable { immediate } ->
            let muts = if immediate then env.scope.muts else Ident.Set.add id env.scope.muts in
            { env.scope with owned; muts; imm = set_imm env.scope.imm id immediate },
            (fun next -> Anf.MutLet (id, ce', next))
      in
      let body' = transform_aexpr { env with scope } body in
      let body_with_dead_after = emit_drops env dead_after body' in
      let is_pure_tail =
        tail_result && Ident.Set.is_empty rem_after_before && Ident.Set.is_empty dead_after
      in
      let node =
        emit_shadowed_call env ~ce:ce' ~ce_may_raise ~is_pure_tail
          ~rem_after_before ~body_cont:body_with_dead_after make_let
      in
      emit_drops env dead_before node)

and transform_branch (env : state) (arm : Anf.aexpr) : Anf.aexpr =
  let live = include_try_owners env arm (live_with_handlers env arm) in
  let dead = Ident.Set.diff env.scope.owned live in
  let arm' = transform_aexpr { env with scope = { env.scope with owned = Ident.Set.diff env.scope.owned dead } } arm in
  emit_drops env dead arm'

and transform_pure_group env (bindings : Anf.rec_binding list) body =
  let plan = recursive_borrows ~yielding:env.facts.yielding ~borrowed:(borrowed_flags env) bindings in
  let env, workers =
    List.fold_left
      (fun (env, workers) (rb : Anf.rec_binding) ->
        let flags = Ident.Map.find rb.id plan in
        if not (List.exists Fun.id flags) then env, workers
        else
          let worker, env = add_borrowed_entry env rb.id flags in
          let params =
            List.fold_left2
              (fun acc (param, _) borrow ->
                if borrow then Ident.Set.add param acc else acc)
              Ident.Set.empty rb.def.params flags
          in
          env, (worker, params, { rb.def with private_entry = not (export_borrow env rb.id) }) :: workers)
      (env, []) bindings
  in
  let bindings =
    List.map (fun (rb : Anf.rec_binding) ->
      { rb with def = transform_fun env ~self_id:(Some rb.id) ~has_closure:false rb.def })
      bindings
  in
  let body = transform_aexpr env body in
  let workers =
    List.rev_map (fun (id, borrowed_params, def) ->
      let def =
        transform_fun env ~self_id:(Some id) ~has_closure:false
          ~borrowed_params def
      in
      { Anf.id; def }) workers
  in
  let include_body used (rb : Anf.rec_binding) =
    Ident.Set.union used (Anf.free_vars rb.def.body)
  in
  let exported_workers = List.fold_left (fun roots (rb : Anf.rec_binding) ->
    if rb.def.private_entry then roots else Ident.Set.add rb.id roots)
    (Anf.free_vars body) workers in
  let used = Anf.reachable_functions (List.fold_left include_body exported_workers bindings)
      (List.map (fun (rb : Anf.rec_binding) -> rb.id, rb.def) workers) in
  LetRec (bindings @ List.filter (fun (rb : Anf.rec_binding) -> Ident.Set.mem rb.id used) workers, body)

and transform_fun (env : state) ~self_id ~has_closure
    ?(borrowed_params = Ident.Set.empty) (lf : Anf.lfunction) :
    Anf.lfunction =
  let params = Ident.Set.of_list (Anf.bound_parameters lf) in
  let closure_owner =
    if not has_closure then None
    else match self_id with
      | Some _ -> self_id
      | None -> Some (Ident.create_local "closure_owner")
  in
  let owned =
    let parameters = Ident.Set.diff params borrowed_params in
    Option.fold ~none:parameters ~some:(fun id -> Ident.Set.add id parameters) closure_owner
  in
  let view_owners =
    match closure_owner with
    | None -> Ident.Map.empty
    | Some owner ->
        let captures =
          Ident.Set.remove owner (Ident.Set.diff (Anf.parameter_free_vars lf) env.facts.pure)
        in
        let owner = Ident.Set.singleton owner in
        Ident.Set.fold (fun id views -> Ident.Map.add id owner views) captures Ident.Map.empty
  in
  let borrowed = Ident.Set.diff (Ident.Set.union env.scope.borrowed borrowed_params) owned in
  let scope =
    { Scope.empty with owned; borrowed; view_owners;
      imm = Ident.Set.union (Ident.Set.diff env.scope.imm params) (imm_params_of lf) }
  in
  let fn_env = { env with scope; exn = Exn_frame.function_root } in
  let live_body = live_with_handlers fn_env lf.body in
  let dead = Ident.Set.diff owned live_body in
  let body =
    transform_aexpr { fn_env with scope = { scope with owned = Ident.Set.diff owned dead } }
      lf.body
  in
  { lf with closure_owner; body = emit_drops fn_env dead body }

and rebuild_cexpr (ce : Anf.cexpr) (atoms' : Anf.atom list) : Anf.cexpr =
  match (ce, atoms') with
  | Atom _, [ a ] -> Atom a
  | MakeBlock (tag, scan, _), args -> MakeBlock (tag, scan, args)
  | AllocReuse (tok, tag, scan, _), args -> AllocReuse (tok, tag, scan, args)
  | MakeArray (kind, _), args -> MakeArray (kind, args)
  | SetField (i, repr, arg, _), [ rhs ] -> SetField (i, repr, arg, rhs)
  | ArraySet (s, k, arr, idx, _), [ v ] -> ArraySet (s, k, arr, idx, v)
  | MakeArrayInit (len, _), [ init ] -> MakeArrayInit (len, init)
  | App _, fn :: args -> App (fn, args)
  | ScalarApp (_, sig_, sargs), fn_atom :: boxed_consumed ->
      let fn' = match fn_atom with Var v -> v | _ -> assert false in
      ScalarApp (fn', sig_, restore_scalar_boxed sargs boxed_consumed)
  | DirectApp (({ borrowed_entry = Some (_, flags); _ } as target), original), args ->
      DirectApp (target, restore_borrowed (List.combine flags original) args)
  | DirectApp (target, _), args -> DirectApp (target, args)
  | DirectScalarApp (target, sym, sig_, sargs), boxed_consumed ->
      DirectScalarApp (target, sym, sig_, restore_scalar_boxed sargs boxed_consumed)
  | Recur (Some _, _), Var self :: args -> Recur (Some self, args)
  | Recur (None, _), args -> Recur (None, args)
  | Assign (id, _), [ rhs ] -> Assign (id, rhs)
  | AssignImm (id, _), [ rhs ] -> AssignImm (id, rhs)
  | StoreModuleSlot (id, _), [ value ] -> StoreModuleSlot (id, value)
  | _ -> ce

let run_with_effects ?(exported = []) ?(borrow_paths = true) (prog : Anf.program) =
  let facts = Program_facts.analyze ~exported prog in
  let exported_workers = Hashtbl.create 16 and borrowed_params = Hashtbl.create 16 in
  let init_env =
    { facts; scope = Scope.empty; exn = Exn_frame.root;
      borrowed_entries = Ident.Map.empty;
      descent = (if borrow_paths then Discover else Disabled); exported_workers;
      borrowed_params }
  in
  let code = transform_aexpr init_env prog.code in
  let workers id =
    Option.map (fun entry -> entry.worker, entry.borrow)
      (Hashtbl.find_opt exported_workers id)
  in
  { prog with code }, Program_facts.effects facts, workers,
  Ident.Map.of_seq (Hashtbl.to_seq borrowed_params)

let run prog = let prog, _, _, _ = run_with_effects prog in prog
