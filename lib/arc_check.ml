(* Path-by-path ownership check of ANF after [Arc_pass]. *)

open Anf
open Arc_analysis

module Violation = struct
  type t = { context : string; message : string }

  let to_string { context; message } = context ^ ": " ^ message
end

module Labels = Map.Make (Int)

exception Broken of string

let broken fmt = Printf.ksprintf (fun message -> raise (Broken message)) fmt
let name = Ident.unique_name

module State = struct
  (* What keeps a value alive while this frame holds no reference to it. *)
  type lender = Nobody | Outside | Value of Ident.t | Slot of Ident.t

  (* A loan may or may not hold its reference, so only the lender keeps it
     alive, and the frame may do nothing with the reference but release it. *)
  type reference = { held : int; lender : lender; loan : bool }

  type t = {
    refs : reference Ident.Map.t;
    (* Values and slots known to be immediate on this path. *)
    immediate : Ident.Set.t;
    slots : Ident.Set.t;
    loans : Ident.Set.t;
    tokens : Ident.Set.t;
    shadow : (Ident.t list * Ident.t list) list;
    (* The values proved immediate when a test result is true. *)
    implied : Ident.Set.t Ident.Map.t;
  }

  let empty =
    { refs = Ident.Map.empty; immediate = Ident.Set.empty; slots = Ident.Set.empty;
      loans = Ident.Set.empty; tokens = Ident.Set.empty; shadow = []; implied = Ident.Map.empty }

  let unowned = { held = 0; lender = Nobody; loan = false }
  let find id st = Option.value ~default:unowned (Ident.Map.find_opt id st.refs)

  let is_immediate id st = Ident.Set.mem id st.immediate

  let rec is_alive id st =
    is_immediate id st || Ident.Set.mem id st.slots
    || match find id st with
       | { held; loan = false; _ } when held > 0 -> true
       | { held = 0; loan = true; _ } -> false
       | { lender = Nobody; _ } -> false
       | { lender = Outside; _ } -> true
       | { lender = Value owner | Slot owner; _ } -> is_alive owner st

  let forget id st =
    if (find id st).held > 0 && not (is_immediate id st) then broken "leaks %s by rebinding it" (name id);
    { st with refs = Ident.Map.remove id st.refs;
              immediate = Ident.Set.remove id st.immediate;
              implied = Ident.Map.remove id st.implied }

  let assume_immediate id st = { st with immediate = Ident.Set.add id st.immediate }

  let bind id ~immediate reference st =
    let st = forget id st in
    if immediate then assume_immediate id st
    else { st with refs = Ident.Map.add id reference st.refs }

  let owned = { held = 1; lender = Nobody; loan = false }

  let lend id ~immediate lender st =
    let st = bind id ~immediate { held = 1; lender; loan = true } st in
    if immediate then st else { st with loans = Ident.Set.add id st.loans }

  (* The fields that lend these values may have changed. *)
  let end_loans st =
    { st with loans = Ident.Set.empty;
              refs = Ident.Set.fold (fun id refs ->
                Ident.Map.update id (Option.map (fun loan -> { loan with lender = Nobody })) refs)
                st.loans st.refs }

  let retain id st =
    if is_immediate id st then st
    else if not (is_alive id st) then
      broken "reads %s after its last reference is gone" (name id)
    else
      let reference = find id st in
      if reference.loan then broken "retains the loan %s" (name id);
      { st with refs = Ident.Map.add id { reference with held = reference.held + 1 } st.refs }

  let release id st =
    if is_immediate id st then st
    else
      let reference = find id st in
      if reference.held = 0 then broken "gives up a reference to %s that it does not hold" (name id);
      { st with refs = Ident.Map.add id { reference with held = reference.held - 1 } st.refs }

  let give_up id st =
    if (find id st).loan && not (is_immediate id st) then broken "gives away the loan %s" (name id);
    release id st

  let read id st =
    if not (is_alive id st) then broken "reads %s after its last reference is gone" (name id)

  let release_slot id st =
    if is_immediate id st then st
    else if not (Ident.Set.mem id st.slots) then
      broken "gives up the slot %s that it does not hold" (name id)
    else { st with slots = Ident.Set.remove id st.slots }

  (* The slot drops its old value, so its unretained snapshots die. *)
  let overwrite slot st =
    let lender_after = function Slot id when Ident.same id slot -> Nobody | lender -> lender in
    { st with refs = Ident.Map.map (fun reference ->
        { reference with lender = lender_after reference.lender }) st.refs }

  let close_token token st =
    if not (Ident.Set.mem token st.tokens) then
      broken "gives up the reuse token %s that it does not hold" (name token);
    { st with tokens = Ident.Set.remove token st.tokens }

  (* Leave for a point where only the names bound in [scope] exist. *)
  let leave ~scope st =
    let refs = Ident.Map.filter (fun id { held; _ } ->
      Ident.Map.mem id scope.refs
      || if held > 0 && not (is_immediate id st) then broken "leaks %s" (name id) else false)
      st.refs in
    let no_leak kind inner outer =
      Option.iter (fun id -> broken "leaks the %s %s" kind (name id))
        (Ident.Set.choose_opt (Ident.Set.diff inner outer)) in
    no_leak "slot" st.slots scope.slots;
    no_leak "reuse token" st.tokens scope.tokens;
    if st.shadow <> scope.shadow then broken "leaves the shadow stack unbalanced";
    { st with refs }

  let merge a b =
    if a == b then a
    else begin
      let agree x y =
        Option.iter (fun id -> broken "paths disagree about %s" (name id))
          (Ident.Set.choose_opt (Ident.Set.union (Ident.Set.diff x y) (Ident.Set.diff y x))) in
      agree a.slots b.slots;
      agree a.tokens b.tokens;
      if a.shadow <> b.shadow then broken "paths disagree about the shadow stack";
      let refs = if a.refs == b.refs then a.refs else
        Ident.Map.merge (fun id x y ->
          (* An immediate has no count, so the other path decides. *)
          if is_immediate id a then y
          else if is_immediate id b then x
          else match x, y with
            | Some x', Some y' when x' = y' -> x
            | _ ->
                let x = Option.value ~default:unowned x and y = Option.value ~default:unowned y in
                if x.held <> y.held then
                  broken "paths disagree about %s: %d and %d references" (name id) x.held y.held;
                Some { held = x.held; lender = Nobody; loan = x.loan || y.loan }) a.refs b.refs in
      { a with refs; loans = Ident.Set.union a.loans b.loans; immediate = Ident.Set.inter a.immediate b.immediate;
               implied = if a.implied == b.implied then a.implied else
                 Ident.Map.merge (fun _ x y -> match x, y with
                   | Some x, Some y -> Some (Ident.Set.inter x y)
                   | _ -> None) a.implied b.implied }
    end

  let equal a b =
    a == b
    || Ident.Map.equal ( = ) a.refs b.refs
       && Ident.Set.equal a.immediate b.immediate
       && Ident.Map.equal Ident.Set.equal a.implied b.implied

  (* Discarding a suspended frame releases exactly its shadow entries. *)
  let check_suspension st =
    let counted id = not (is_immediate id st) in
    let compare_lists ~kind expected actual =
      let rec go = function
        | [], [] -> ()
        | id :: held, other :: shadowed when Ident.same id other -> go (held, shadowed)
        | id :: _, other :: _ when Ident.compare id other > 0 -> extra other
        | id :: _, _ -> broken "can suspend while %s %s is missing from the shadow stack" kind (name id)
        | [], id :: _ -> extra id
      and extra id = broken "can suspend while the shadow stack holds an extra %s %s" kind (name id) in
      go (List.sort Ident.compare expected, List.sort Ident.compare actual)
    in
    let held_values =
      Ident.Map.fold (fun id { held; _ } acc ->
        if counted id then List.init held (fun _ -> id) @ acc else acc) st.refs []
      @ Ident.Set.elements st.slots in
    let shadowed_values = List.concat_map fst st.shadow |> List.filter counted in
    let held_tokens = Ident.Set.elements st.tokens in
    let shadowed_tokens = List.concat_map snd st.shadow in
    compare_lists ~kind:"value" held_values shadowed_values;
    compare_lists ~kind:"reuse token" held_tokens shadowed_tokens
end

(* Where control leaves a region: the merged state and whether every result
   is immediate. [None] means that no path arrives. *)
module Exit = struct
  type t = (State.t * bool) option

  let merge (a : t) (b : t) : t =
    match a, b with
    | None, exit | exit, None -> exit
    | Some (a, x), Some (b, y) -> Some (State.merge a b, x && y)
end

module Handler = struct
  type t = {
    scope : State.t;
    mutable arrivals : (State.t * bool list) option;
  }

  let create scope = { scope; arrivals = None }

  let arrive handler ~immediate state =
    let state = State.leave ~scope:handler.scope state in
    handler.arrivals <- Some (match handler.arrivals with
      | None -> state, immediate
      | Some (previous, flags) when List.compare_lengths flags immediate = 0 ->
          State.merge previous state, List.map2 ( && ) flags immediate
      | Some _ -> broken "exits to one handler with different argument counts")
end

type frame = {
  scope : State.t;  (** A [Halt] leaves for this scope. *)
  returns : bool;  (** A [Halt] is also the end of the function. *)
  arity : int;
  handlers : Handler.t Labels.t;
  catch : Handler.t option;
}

type program_state = {
  facts : Program_facts.t;
  borrowed_params : bool list Ident.Map.t;
  checked : (Ident.t, unit) Hashtbl.t;
  mutable violations : Violation.t list;
}

let is_static env id = Ident.Set.mem id env.facts.pure

let atom_immediate env (st : State.t) = atom_is_imm ~pure:env.facts.pure st.immediate

let read_all env ids st =
  Ident.Set.iter (fun id -> if not (is_static env id) then State.read id st) ids

let read_atom env atom st = read_all env (atom_vars atom) st

let consume env st = function
  | Var id when is_static env id ->
      if Ident.Map.mem id env.borrowed_params then
        broken "the borrowed entry %s escapes as an owning function" (name id);
      st
  | Var id -> State.give_up id st
  | atom when atom_immediate env st atom -> st
  | atom ->
      let source = Ident.Set.elements (atom_vars atom) |> List.map name |> String.concat ", " in
      broken "gives up a borrowed read of %s that it does not hold" source

(* An alternate entry leaves the marked arguments with the caller. *)
let operands env ce =
  let split fn args =
    Option.map (fun flags ->
      if List.compare_lengths flags args <> 0 then
        broken "calls the borrowed entry %s with the wrong argument count" (name fn);
      List.combine flags args) (Ident.Map.find_opt fn env.borrowed_params)
  in
  let partition pairs =
    let borrowed, consumed = List.partition_map (function
      | true, atom -> Either.Left atom | false, atom -> Either.Right atom) pairs in
    atoms_vars borrowed, consumed in
  match ce with
  | App (Var fn, args) ->
      (match split fn args with
       | Some pairs -> partition pairs
       | None -> atom_operands ce)
  | ScalarApp (fn, _, args) ->
      (match split fn args with
       | Some pairs ->
           partition (List.map (function
             | borrow, Boxed_arg atom -> borrow, atom
             | _, Scalar_arg (_, Boxed_scalar atom) -> true, atom
             | _, Scalar_arg (_, Raw_scalar _) -> true, Unit) pairs)
       | None -> atom_operands ce)
  | ce -> atom_operands ce

(* Safe to run on the garbage result of a call that raised. *)
let rec ignores_failure = function
  | Halt _ | HaltScalar _ -> true
  | Let (_, ce, next) ->
      (match ce with
       | Atom _ | Binop _ | IntSelect _ | Unop ((Neg | Not | Offset _ | Isint), _)
       | FloatOfInt _ | IntegerOfInt _ | FloatBinop _ | FloatSign _ | FloatCompare _
       | IntOfFloat _ | IntOfInteger _ | IntegerNeg _ | IntegerConvert _ | IntegerBinop _
       | IntegerCompare _ | IntegerShift _ ->
           not (operation_can_raise ~finalizers:true Ident.Map.empty Ident.Set.empty ce)
       | _ -> false)
      && ignores_failure next
  | _ -> false

let implied_by (st : State.t) = function
  | Unop (Isint, Var id) -> Some (Ident.Set.singleton id)
  | Atom (Var id) -> Ident.Map.find_opt id st.implied
  | Binop (And, Var a, Var b) ->
      let of_ id = Option.value ~default:Ident.Set.empty (Ident.Map.find_opt id st.implied) in
      Some (Ident.Set.union (of_ a) (of_ b))
  | _ -> None

let on_true (st : State.t) = function
  | Var id ->
      Option.fold ~none:st ~some:(fun ids -> Ident.Set.fold State.assume_immediate ids st)
        (Ident.Map.find_opt id st.implied)
  | _ -> st

(* Zero is the only value on this edge. *)
let on_constant st = function Var id -> State.assume_immediate id st | _ -> st

let can_overwrite_fields = function
  | App _ | DirectApp _ | ScalarApp _ | DirectScalarApp _ | Ccall _ | NativeCcall _
  | Builtin _ | PollFinalizers | ImportDependency _ | SetField _ | SetBoxedFloatField _
  | ArraySet (_, (Addr_array | Generic_array), _, _, _) -> true
  | _ -> false

let run_operation env st ce =
  let borrowed, consumed = operands env ce in
  let st = List.fold_left (consume env) st consumed in
  let st = match ce with
    | AllocReuse ({ primary; fallback }, _, _, _) ->
        Option.fold ~none:Fun.id ~some:State.close_token fallback (State.close_token primary st)
    | Assign (slot, _) ->
        read_all env (Ident.Set.singleton slot) st;
        State.overwrite slot st
    | AssignImm (slot, _) when not (State.is_immediate slot st) ->
        broken "stores an immediate over the reference in %s" (name slot)
    | _ -> st
  in
  (* The operation reads these after the consumed operands may be gone. *)
  read_all env borrowed st;
  let st = if can_overwrite_fields ce then State.end_loans st else st in
  if call_can_suspend env.facts.known_funs env.facts.yielding ce then State.check_suspension st;
  st

let can_raise env ~finalizers ce =
  let raising = if finalizers then env.facts.raising else env.facts.ordinary_raising in
  operation_can_raise ~finalizers env.facts.known_funs raising ce

let result_immediate env (st : State.t) id ce =
  Ident.Set.mem id env.facts.typed_imm
  || cexpr_is_imm ~pure:env.facts.pure ~imm_funs:env.facts.imm_funs st.immediate ce

let captures env ~group lf =
  Ident.Set.filter (fun id -> not (is_static env id || Ident.Set.mem id group))
    (function_free_vars lf)

let rec lender env st = function
  | BorrowedField (_, base) -> lender env st base
  | Var owner when not (is_static env owner || State.is_immediate owner st) -> State.Value owner
  | MutVar slot -> Slot slot
  | _ -> Outside

let rec check_body env frame st expr : Exit.t =
  let continue st next = check_body env frame st next in
  let branch st next = check_body env frame st next in
  match expr with
  | Halt atom ->
      let immediate = atom_immediate env st atom in
      Some (State.leave ~scope:frame.scope (consume env st atom), immediate)
  | HaltScalar _ -> Some (State.leave ~scope:frame.scope st, true)
  | Raise (_, _, atom) -> unwind frame (consume env st atom)
  | Unwind -> unwind frame st
  | StaticRaise (label, args) ->
      let immediate = List.map (atom_immediate env st) args in
      let st = List.fold_left (consume env) st args in
      (match Labels.find_opt label frame.handlers with
       | Some handler -> Handler.arrive handler ~immediate st
       | None -> broken "exits to the unknown handler %d" label);
      None
  | Retain (id, next) ->
      continue (if is_static env id then st else State.retain id st) next
  | Release (id, next) ->
      continue (if is_static env id then st else State.release id st) next
  | ReleaseMut (id, next) -> continue (State.release_slot id st) next
  | DropReuse (id, token, next) ->
      let st = State.give_up id st in
      continue { st with tokens = Ident.Set.add token st.tokens } next
  | FreeReuse (token, next) -> continue (State.close_token token st) next
  | ShadowPush (values, slots, tokens, next) ->
      continue { st with shadow = (values @ slots, tokens) :: st.shadow } next
  | ShadowPop (values, tokens, next) ->
      (match st.shadow with
       | (s_values, s_tokens) :: shadow
         when List.length s_values = values && List.length s_tokens = tokens ->
           continue { st with shadow } next
       | _ -> broken "pops (%d, %d) entries that do not match the shadow stack" values tokens)
  | Let (id, Fun lf, next) ->
      if is_static env id then begin
        check_function env id lf st;
        continue st next
      end else begin
        let captured = captures env ~group:Ident.Set.empty lf in
        check_function env id lf st;
        let st = Ident.Set.fold State.give_up captured st in
        continue (State.bind id ~immediate:false State.owned st) next
      end
  | LetRec (bindings, next) -> check_group env frame st bindings next
  | Let (_, Recur (self, args), _) ->
      if not frame.returns then broken "jumps back outside tail position";
      if List.length args <> frame.arity then broken "jumps back with the wrong argument count";
      let self = Option.to_list (Option.map (fun id -> Var id) self) in
      ignore (State.leave ~scope:State.empty (List.fold_left (consume env) st (self @ args)));
      None
  | Let (id, Atom ((MutVar _ | BorrowedField _ | ModuleSlot _) as source), next) ->
      read_atom env source st;
      let immediate = Ident.Set.mem id env.facts.typed_imm || atom_immediate env st source in
      continue (State.bind id ~immediate { State.unowned with lender = lender env st source } st) next
  | Let (id, Field (_, Loaned_field, owner), next) ->
      read_atom env owner st;
      let immediate = Ident.Set.mem id env.facts.typed_imm in
      continue (State.lend id ~immediate (lender env st owner) st) next
  | Let (id, ce, next) ->
      let immediate = result_immediate env st id ce in
      let implied = implied_by st ce in
      check_operation env frame st ce next (fun st ->
        let st = State.bind id ~immediate State.owned st in
        match implied with
        | None -> st
        | Some ids -> { st with implied = Ident.Map.add id ids st.implied })
  | MutLet (id, ce, next) ->
      let { Program_facts.typed_imm; pure; imm_funs; _ } = env.facts in
      let immediate = mutlet_is_imm ~typed_imm ~pure ~imm_funs st.immediate id ce next in
      check_operation env frame st ce next (fun st ->
        if immediate then State.assume_immediate id st
        else { st with slots = Ident.Set.add id st.slots })
  | CheckExn (_, on_error, on_ok) ->
      Exit.merge (branch st on_error) (branch st on_ok)
  | LetJoin (id, first, next) ->
      let region = { frame with scope = st; returns = false } in
      (match check_body env region st first with
       | None -> None
       | Some (st, immediate) ->
           let immediate = immediate || Ident.Set.mem id env.facts.typed_imm || returns_scalar first in
           continue (State.bind id ~immediate State.owned st) next)
  | If (test, yes, no) | ScalarIf (_, test, yes, no) ->
      read_atom env test st;
      Exit.merge (branch (on_true st test) yes) (branch (on_constant st test) no)
  | Switch (scrutinee, { consts; blocks; fail; _ }) ->
      read_atom env scrutinee st;
      let arms st = List.fold_left (fun exit (_, arm) -> Exit.merge exit (branch st arm)) in
      let exit = arms st (arms (on_constant st scrutinee) None consts) blocks in
      Option.fold ~none:exit ~some:(fun arm -> Exit.merge exit (branch st arm)) fail
  | StringSwitch (scrutinee, _, _) ->
      read_atom env scrutinee st;
      fold_children (fun exit arm -> Exit.merge exit (branch st arm)) None expr
  | StaticCatch (body, label, binders, handler, _) ->
      let target = Handler.create st in
      let normal = check_body env
          { frame with handlers = Labels.add label target frame.handlers } st body in
      (match target.arrivals with
       | None -> normal
       | Some (st, immediate) ->
           if List.compare_lengths binders immediate <> 0 then
             broken "handler %d binds the wrong argument count" label;
           let st = List.fold_left2 (fun st id immediate ->
             let immediate = immediate || Ident.Set.mem id env.facts.typed_imm in
             State.bind id ~immediate State.owned st) st binders immediate in
           Exit.merge normal (branch st handler))
  | TryWith (body, exn, handler) ->
      let target = Handler.create st in
      let normal = check_body env { frame with catch = Some target; returns = false } st body in
      (match target.arrivals with
       | None -> normal
       | Some (st, _) ->
           Exit.merge normal (branch (State.bind exn ~immediate:false State.owned st) handler))
  | While (test, body) ->
      check_loop env frame st (fun region st ->
        match check_body env region st test with
        | None -> None, None
        | Some (after_test, _) ->
            let region = { region with scope = after_test } in
            check_body env region after_test body, Some after_test)
  | For (index, first, last, _, body) ->
      read_atom env first st;
      read_atom env last st;
      check_loop env frame st (fun region st ->
        let st' = State.bind index ~immediate:true State.owned st in
        check_body env region st' body, Some st)

and unwind frame st =
  (match frame.catch with
   | Some handler -> Handler.arrive handler ~immediate:[] st
   | None -> ignore (State.leave ~scope:State.empty st));
  None

(* [bind] adds the result, which does not exist if the operation raised. *)
and check_operation env frame st ce next bind =
  let failed = run_operation env st ce in
  let raises = can_raise env ~finalizers:true ce in
  match next with
  | CheckExn (kind, on_error, on_ok) ->
      if kind <> May_raise && ce <> PollFinalizers && can_raise env ~finalizers:false ce then
        broken "guards an ordinary exception with a finalizer check";
      let exit = check_body env frame failed on_error in
      Exit.merge exit (check_body env frame (bind failed) on_ok)
  | _ ->
      if raises then begin
        if not (frame.returns && ignores_failure next) then
          broken "continues after an operation without checking for its exception";
        ignore (State.leave ~scope:State.empty failed)
      end;
      check_body env frame (bind failed) next

(* Every iteration must restore the state at the loop head. An iteration can
   still end a borrow, so repeat with the weaker state until it is stable. *)
and check_loop env frame st iterate =
  let rec settle head =
    match iterate { frame with scope = head; returns = false } head with
    | Some (_, false), _ -> broken "leaks the result of a loop body"
    | None, leaves -> leaves
    | Some (back, true), leaves ->
        let next = State.merge head back in
        if State.equal head next then leaves else settle next
  in
  Option.map (fun st -> State.leave ~scope:frame.scope st, true) (settle st)

and check_group env frame st bindings next =
  let group = List.fold_left (fun ids rb -> Ident.Set.add rb.id ids) Ident.Set.empty bindings in
  let defined = Ident.Set.filter (fun id -> not (is_static env id)) group in
  List.iter (fun rb -> check_function env rb.id rb.def st) bindings;
  let st = List.fold_left (fun st rb ->
    if is_static env rb.id then st
    else Ident.Set.fold State.give_up (captures env ~group rb.def) st) st bindings in
  let st = Ident.Set.fold (fun id -> State.bind id ~immediate:false State.owned) defined st in
  check_body env frame st next

and check_function env id lf (outer : State.t) =
  if not (Hashtbl.mem env.checked id) then begin
    Hashtbl.add env.checked id ();
    let immediates = Ident.Set.union (imm_params_of lf) env.facts.typed_imm in
    let flags = Option.value ~default:(List.map (fun _ -> false) lf.params)
        (Ident.Map.find_opt id env.borrowed_params) in
    let bind_param st (param, _) borrowed =
      let reference = if borrowed then { State.unowned with lender = Outside } else State.owned in
      State.bind param ~immediate:(Ident.Set.mem param immediates) reference st in
    let lender = Option.fold ~none:State.Nobody ~some:(fun id -> State.Value id) lf.closure_owner in
    let st = Ident.Set.fold (fun capture st ->
      State.bind capture ~immediate:(State.is_immediate capture outer)
        { State.unowned with lender } st) (captures env ~group:Ident.Set.empty lf) State.empty in
    let owners = Option.to_list lf.closure_owner @ List.map (fun (_, (_, owner)) -> owner) lf.loop_scalars in
    let st = List.fold_left (fun st id -> State.bind id ~immediate:false State.owned st) st owners in
    try
      if List.compare_lengths lf.params flags <> 0 then
        broken "borrowed parameter flags do not match parameter count";
      let st = List.fold_left2 bind_param st lf.params flags in
      let frame = { scope = State.empty; returns = true; catch = None; handlers = Labels.empty;
                    arity = List.length lf.params + List.length lf.loop_scalars } in
      ignore (check_body env frame st lf.body)
    with Broken message ->
      env.violations <- { context = name id; message } :: env.violations
  end

let check ~borrowed_params (prog : program) =
  let env = { facts = Program_facts.analyze ~exported:[] prog; borrowed_params;
              checked = Hashtbl.create 64; violations = [] } in
  let frame = { scope = State.empty; returns = true; catch = None;
                handlers = Labels.empty; arity = 0 } in
  (try ignore (check_body env frame State.empty prog.code)
   with Broken message ->
     env.violations <- { context = Ident.name prog.module_ident; message } :: env.violations);
  List.rev env.violations
