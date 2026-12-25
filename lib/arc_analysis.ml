(* Immutable ownership and effect facts shared by ARC transformations. *)

let atom_is_imm ~pure imm (a : Anf.atom) =
  match a with
  | Int _ | Char _ | Unit | String _ | Float _ | Int32 _ | Int64 _
  | Nativeint _ | ConstFloatArray _ | ConstBlock _ ->
      true
  | Var id -> Ident.Set.mem id imm || Ident.Set.mem id pure
  | MutVar id -> Ident.Set.mem id imm
  | ModuleSlot (_, kind) -> kind = Lambda.Pintval
  | BorrowedField _ -> false

let cexpr_is_imm ~pure ~imm_funs imm (ce : Anf.cexpr) =
  match ce with
  | Atom a -> atom_is_imm ~pure imm a
  | Binop _ | Unop _ | IntSelect _ | Field (_, Immediate_field, _) | ArrayGet (_, Int_array, _, _)
  | SetField _ | FloatField _ | SetFloatField _ | SetBoxedFloatField _ | OffsetRef _ | StringGet _
  | BytesSet _ | BytesSetN _ | Bswap16 _ | ArraySet _ | Builtin _ | Assign _ | AssignImm _
  | ReadScalarSlot _ | AssignScalar _ | StoreModuleSlot _ | ImportDependency _ ->
      true
  | BytesGetN _ -> true
  | BswapBint _ -> false
  | IntegerOfInt _ | IntOfInteger _ | IntegerConvert _
  | FloatArrayGet _ | FloatArraySet _ | FloatOfInt _ | IntOfFloat _
  | FloatSign _ | FloatCompare _ | KeepAlive _ -> true
  | MakeBlock (_, _, []) | ScalarLoad _ | ScalarValue _ | FloatBinop _ | FloatMath _ | IntegerBinop _ | IntegerCompare _ | IntegerNeg _ | IntegerShift _ | ScalarStore _ -> true
  | PollFinalizers | LoopPollDue _ -> true
  (* [ocamlcc_init_finish] makes the block of a unit immortal. *)
  | GetGlobal _ -> true
  | Ccall (name, _) -> Ccalls.returns_imm name
  | NativeCcall ({ primitive; _ }, _) ->
      not (Primitive.equal_native_repr primitive.prim_native_repr_res Same_as_ocaml_repr)
  | DirectApp (target, _) -> target.returns_immediate
  | ScalarApp (_, { return_rep = Some _; _ }, _)
  | DirectScalarApp (_, _, { return_rep = Some _; _ }, _) -> true
  | ScalarApp (fn, { return_rep = None; _ }, args) -> (
      match Ident.Map.find_opt fn imm_funs with
      | Some arity -> List.length args = arity
      | None -> false)
  | DirectScalarApp (target, _, { return_rep = None; _ }, _) -> target.returns_immediate
  | App (Var fn, args) -> (
      match Ident.Map.find_opt fn imm_funs with
      | Some arity -> List.length args = arity
      | None -> false)
  | MakeBlock _ | AllocReuse _ | MakeArray _ | Field _ | BoxScalar _
  | BigarrayAccess _ | ArrayGet _ | CreateBytes _ | MakeArrayInit _ | App _
  | Fun _ | Recur _ ->
      false

let imm_params_of (lf : Anf.lfunction) : Ident.Set.t =
  let base = Ident.Set.of_list (List.map fst lf.loop_scalars @ List.map fst lf.scalar_params) in
  List.fold_left
    (fun s (p, vk) ->
      match vk with Lambda.Pintval -> Ident.Set.add p s | _ -> s)
    base lf.params

let set_imm imm id proven =
  if proven then Ident.Set.add id imm else Ident.Set.remove id imm

(* Static catches consume local exits in their body. Track each argument
   independently, intersecting the facts supplied by all incoming exits. *)
let observe_exit imm_args args =
  let incoming = List.map imm_args args in
  function
  | None -> Some incoming
  | Some previous when List.length previous = List.length incoming ->
      Some (List.map2 ( && ) previous incoming)
  | Some _ -> Some []

let binders_imm typed_imm binders observed =
  let typed = Ident.Set.inter typed_imm (Ident.Set.of_list binders) in
  match observed with
  | Some kinds when List.length kinds = List.length binders ->
      List.fold_left2
        (fun imm id inferred -> if inferred then Ident.Set.add id imm else imm)
        typed binders kinds
  | _ -> typed

(* A mutable slot can use the immediate convention for its whole scope
   only if every write is immediate and the slot is local to this frame. *)
let scan_immediates ~typed_imm ~pure ~imm_funs ?(exits = []) ?mutable_slot imm e =
  let ce_imm = cexpr_is_imm ~pure ~imm_funs in
  let bind imm id inferred = set_imm imm id (inferred || Ident.Set.mem id typed_imm) in
  let check_closure (lf : Anf.lfunction) =
    Option.iter
      (fun (slot, valid) ->
        if Ident.Set.mem slot (Anf.free_vars lf.body) then valid := false)
      mutable_slot
  in
  let observe_binding imm = function
    | Anf.Assign (slot, rhs) | AssignImm (slot, rhs) ->
        Option.iter
          (fun (watched, valid) ->
            if Ident.same slot watched && not (atom_is_imm ~pure imm rhs)
            then valid := false)
          mutable_slot
    | Fun lf -> check_closure lf
    | _ -> ()
  in
  let rec scan exits imm = function
    | Anf.Halt a -> atom_is_imm ~pure imm a
    | HaltScalar _ | Raise _ | Unwind -> true
    | StaticRaise (hid, args) ->
        Option.iter
          (fun observed -> observed := observe_exit (atom_is_imm ~pure imm) args !observed)
          (List.assoc_opt hid exits);
        true
    | Let (id, ce, body) ->
        observe_binding imm ce;
        scan exits (bind imm id (ce_imm imm ce)) body
    | MutLet (id, ce, body) ->
        observe_binding imm ce;
        scan exits (bind imm id false) body
    | LetJoin (id, rhs, body) ->
        let immediate = scan exits imm rhs in
        scan exits (bind imm id immediate) body
    | If (_, a, b) | ScalarIf (_, _, a, b) | CheckExn (_, a, b) ->
        let immediate = scan exits imm a in
        scan exits imm b && immediate
    | TryWith (a, exn, b) ->
        let immediate = scan exits imm a in
        scan exits (Ident.Set.remove exn imm) b && immediate
    | StaticCatch (body, hid, binders, handler, _) ->
        let observed = ref None in
        let immediate = scan ((hid, observed) :: exits) imm body in
        let handler_imm =
          Ident.Set.union
            (Ident.Set.diff imm (Ident.Set.of_list binders))
            (binders_imm typed_imm binders !observed)
        in
        scan exits handler_imm handler && immediate
    | (Switch _ | StringSwitch _) as expr ->
        Anf.fold_children (fun immediate arm -> scan exits imm arm && immediate) true expr
    | While (cond, body) ->
        ignore (scan exits imm cond);
        ignore (scan exits imm body);
        true
    | For (idx, _, _, _, body) ->
        ignore (scan exits (Ident.Set.add idx imm) body);
        true
    | LetRec (bindings, body) ->
        List.iter (fun (rb : Anf.rec_binding) -> check_closure rb.def) bindings;
        scan exits imm body
    | Retain (_, body) | Release (_, body) | ReleaseMut (_, body)
    | DropReuse (_, _, body) | FreeReuse (_, body)
    | ShadowPush (_, _, _, body) | ShadowPop (_, _, body) ->
        scan exits imm body
  in
  scan exits imm e

let aexpr_returns_imm ~typed_imm ~pure ~imm_funs imm e =
  scan_immediates ~typed_imm ~pure ~imm_funs imm e

let handler_immediates ~typed_imm ~pure ~imm_funs imm hid binders body =
  match binders with
  | [] -> Ident.Set.empty
  | _ ->
      let observed = ref None in
      ignore (scan_immediates ~typed_imm ~pure ~imm_funs
                ~exits:[hid, observed] imm body);
      binders_imm typed_imm binders !observed

let mutlet_is_imm ~typed_imm ~pure ~imm_funs imm slot init body =
  if Ident.Set.mem slot typed_imm then true
  else if not (cexpr_is_imm ~pure ~imm_funs imm init) then false
  else
    let valid = ref true in
    ignore (scan_immediates ~typed_imm ~pure ~imm_funs
              ~mutable_slot:(slot, valid) (Ident.Set.add slot imm) body);
    !valid

let compute_imm_funs ~typed_imm ~pure funs =
  let rec fix imm_funs =
    let next, changed =
      List.fold_left
        (fun (acc, ch) (id, (lf : Anf.lfunction)) ->
          if Ident.Map.mem id acc then (acc, ch)
          else if lf.return = Lambda.Pintval
                  || aexpr_returns_imm ~typed_imm ~pure ~imm_funs (imm_params_of lf) lf.body
          then (Ident.Map.add id (List.length lf.params) acc, true)
          else (acc, ch))
        (imm_funs, false) funs
    in
    if changed then fix next else next
  in
  fix Ident.Map.empty

let atom_vars = Anf.Variables.atom Ident.Set.empty

let atoms_vars = List.fold_left Anf.Variables.atom Ident.Set.empty

let split_borrowed flags args =
  List.combine flags args
  |> List.partition_map (function true, a -> Either.Left a | false, a -> Either.Right a)

let split_scalar_args sargs =
  List.partition_map (function
    | Anf.Boxed_arg a -> Either.Right a
    | Scalar_arg (_, Boxed_scalar a) -> Either.Left a
    | Scalar_arg (_, Raw_scalar _) -> Either.Left Anf.Unit) sargs

let atom_operands : Anf.cexpr -> Ident.Set.t * Anf.atom list = function
  | Atom value | StoreModuleSlot (_, value) | Assign (_, value) | AssignImm (_, value) ->
      Ident.Set.empty, [value]
  | MakeBlock (_, _, args) | AllocReuse (_, _, _, args) | MakeArray (_, args)
  | DirectApp ({ borrowed_entry = None; _ }, args) | Recur (None, args) ->
      Ident.Set.empty, args
  | App (fn, args) -> Ident.Set.empty, fn :: args
  | ScalarApp (fn, _, sargs) ->
      let borrowed, consumed = split_scalar_args sargs in
      atoms_vars borrowed, Var fn :: consumed
  | DirectScalarApp (_, _, _, sargs) ->
      let borrowed, consumed = split_scalar_args sargs in
      atoms_vars borrowed, consumed
  | Recur (Some self, args) -> Ident.Set.empty, Var self :: args
  | SetField (_, Lambda.Pointer, owner, value) | MakeArrayInit (owner, value) ->
      atom_vars owner, [value]
  | ArraySet (_, _, owner, index, value) ->
      atoms_vars [owner; index], [value]
  | DirectApp ({ borrowed_entry = Some (_, flags); _ }, args) ->
      let borrowed, consumed = split_borrowed flags args in
      atoms_vars borrowed, consumed
  | ce ->
      Anf.Variables.computation (fun _ -> Ident.Set.empty) Ident.Set.empty ce, []

let pointer_parameters (lf : Anf.lfunction) =
  if lf.loop_scalars <> [] then Ident.Set.empty else
  List.fold_left
    (fun set (id, kind) ->
      if kind = Lambda.Pintval || List.mem_assoc id lf.scalar_params then set
      else Ident.Set.add id set)
    Ident.Set.empty lf.params

let borrow_flags (lf : Anf.lfunction) read_only =
  List.map (fun (param, _) -> Ident.Set.mem param read_only) lf.params

(* A private entry may borrow parameters read locally or forwarded to other
   borrowed arguments. Capturing a parameter makes the closure an owner. *)
let read_only_parameters ~borrowed (lf : Anf.lfunction) =
  let remove_uses params args = Ident.Set.diff params (atoms_vars args) in
  let cexpr params = function
    | Anf.App (Var fn, args) ->
        let params = Ident.Set.remove fn params in
        (match borrowed fn with
         | Some flags when List.length flags = List.length args ->
             List.fold_left2
               (fun params borrows arg ->
                 if borrows then params else Ident.Set.diff params (atom_vars arg))
               params flags args
         | _ -> remove_uses params args)
    | Anf.ScalarApp (fn, _, sargs) ->
        let params = Ident.Set.remove fn params in
        (match borrowed fn with
         | Some flags when List.length flags = List.length sargs ->
             List.fold_left2
               (fun params borrows -> function
                 | Anf.Boxed_arg arg when not borrows -> Ident.Set.diff params (atom_vars arg)
                 | Anf.Boxed_arg _ | Scalar_arg _ -> params)
               params flags sargs
         | _ ->
             let _, consumed = split_scalar_args sargs in
             remove_uses params consumed)
    | App (fn, args) -> remove_uses params (fn :: args)
    | Ccall _ | NativeCcall _ -> params
    | Fun lf -> Ident.Set.diff params (Anf.free_vars lf.body)
    | (SetField (_, Lambda.Pointer, target, _)
      | SetBoxedFloatField (_, target, _)
      | ArraySet (_, (Addr_array | Generic_array), target, _, _)) as ce ->
        let remaining = remove_uses params (snd (atom_operands ce)) in
        (* The caller keeps a sole borrowed parameter alive. With multiple
           borrowed parameters, an overwrite may retire a sibling's owner. *)
        if Ident.Set.cardinal remaining <= 1 then remaining
        else Ident.Set.inter remaining (atom_vars target)
    | ce -> remove_uses params (snd (atom_operands ce))
  in
  let rec scan params expr =
    if Ident.Set.is_empty params then params
    else
      match expr with
      | Anf.Let (_, ce, body) | MutLet (_, ce, body) -> scan (cexpr params ce) body
      | LetRec (defs, body) ->
          let uncaptured = List.fold_left (fun params (rb : Anf.rec_binding) ->
            Ident.Set.diff params (Anf.free_vars rb.def.body)) params defs in
          scan uncaptured body
      | (LetJoin _ | If _ | ScalarIf _ | While _ | TryWith _ | StaticCatch _
        | For _ | Switch _ | StringSwitch _) as branch ->
          Anf.fold_children ~stop:Ident.Set.is_empty scan params branch
      | Halt a | Raise (_, _, a) -> remove_uses params [ a ]
      | StaticRaise (_, args) -> remove_uses params args
      | HaltScalar _ | Unwind -> params
      | _ -> Ident.Set.empty
  in
  scan (pointer_parameters lf) lf.body

(* A unary record operation can have a local return and a suspending slow
   path, e.g. refilling a reader. Only specialize when a path actually
   saves the transfer. The caller must own the argument across the call,
   and prepare_consumed retains it on paths that pass it on. *)
let local_record_parameter (lf : Anf.lfunction) =
  match lf.params with
  | [id, _] when Ident.Set.mem id (pointer_parameters lf) ->
      let rec local read = function
        | Anf.Halt a -> read && not (Ident.Set.mem id (atom_vars a))
        | Let (_, Field (_, _, Var owner), body) ->
            local (read || Ident.same owner id) body
        | Let (_, (PollFinalizers | Binop _ | Unop _ | Atom _ | StringGet _
                  | SetField (_, Lambda.Immediate, _, _)), body) -> local read body
        | (If _ | Switch _) as branch -> Anf.exists_child (local read) branch
        | _ -> false
      in
      if local false lf.body then Ident.Set.singleton id else Ident.Set.empty
  | _ -> Ident.Set.empty

(* An owning entry can lend an entire recursive path if every back edge
   projects the next argument from the same immutable parent. An update
   already needs that parent after the call. A traversal of different
   children uses a shared-root guard to preserve reuse on unique trees. *)
module Descent = struct
  open Anf

  type t = {
    worker : rec_binding;
    borrowed : Ident.Set.t;
    entry : rec_binding;
  }

  type source = Child of int | Same | Other

  let argument parents (param, _) = function
    | Var id when Ident.same id param -> Same
    | Var id ->
        (match Ident.Map.find_opt id parents with
         | Some (parent, index) when Ident.same parent param -> Child index
         | _ -> Other)
    | _ -> Other

  (* Turn [walk (if test then l else r)] into two tail calls. Test
     evaluation stays at the join site, and only variables are selected.
     Both projections can then borrow through the original parent. *)
  let select_child self choice condition = function
    | Let (result, App (Var fn, args), Halt (Var ret))
      when Ident.same self fn && Ident.same result ret &&
           List.exists (function Var v -> Ident.same v choice | _ -> false) args &&
           List.for_all (function Var _ -> true | a -> not (Ident.Set.mem choice (atom_vars a))) args ->
        let branch child =
          let replace = function Var v when Ident.same v choice -> Var child | a -> a in
          let id = Ident.create_local "result" in
          Let (id, App (Var self, List.map replace args), Halt (Var id))
        in
        let rec push = function
          | Let (id, ce, next) -> Option.map (fun body -> Let (id, ce, body)) (push next)
          | If (test, Halt (Var l), Halt (Var r)) -> Some (If (test, branch l, branch r))
          | _ -> None
        in
        push condition
    | _ -> None

  let rewrite rb worker captured =
    let calls = ref [] in
    let rec visit parents = function
      | Let (id, (Field (i, Immutable_field, Var base) as ce), rest) ->
          Let (id, ce, visit (Ident.Map.add id (base, i) parents) rest)
      | Let (id, App (Var self, args), rest)
        when Ident.same self rb.id && List.compare_lengths args rb.def.params = 0 ->
          let sources = List.map2 (argument parents) rb.def.params args in
          calls := (Array.of_list sources, free_vars rest) :: !calls;
          Let (id, App (Var worker, captured @ args), visit parents rest)
      | LetJoin (id, rhs, rest) ->
          (match select_child rb.id id rhs rest with
           | None -> LetJoin (id, visit parents rhs, visit parents rest)
           | Some pushed -> visit parents pushed)
      | Let (id, ce, rest) -> Let (id, ce, visit parents rest)
      | If (test, yes, no) -> If (test, visit parents yes, visit parents no)
      | Switch (arg, cases) -> Switch (arg, map_switch_cases (visit parents) cases)
      | expr -> expr
    in
    let body = visit Ident.Map.empty rb.def.body in
    body, !calls

  type role = Preserved | Guarded | Forwarded | Owned

  let roots params pointers calls =
    let classify i (id, _) =
      let live (_, after) = Ident.Set.mem id after in
      let source (args, _) = args.(i) in
      let role =
        if not (Ident.Set.mem id pointers) then Owned
        else match List.map source calls with
        | Child first :: others when List.for_all (function Child _ -> true | _ -> false) others ->
            if List.for_all live calls then Preserved
            else if List.exists ((<>) (Child first)) others then Guarded
            else Owned
        (* A fold's callback can use the same owner throughout. Only
           keep it when it would otherwise be saved across a call. *)
        | Same :: others when List.for_all ((=) Same) others && List.exists live calls -> Forwarded
        | _ -> Owned
      in
      id, role
    in
    let roles = List.mapi classify params in
    let with_role role = List.filter_map (fun (id, r) -> if r = role then Some id else None) roles in
    let borrow ids = Ident.Set.of_list (ids @ with_role Forwarded) in
    match with_role Preserved, with_role Guarded with
    | [], [] -> None
    | [], root :: _ -> Some (borrow [root], Some root)
    | kept, _ -> Some (borrow kept, None)

  let plan ~captures rb =
    let lf = rb.def in
    let pointers = pointer_parameters lf in
    if lf.scalar_params <> [] || lf.return_scalar <> None || Ident.Set.is_empty pointers then None
    else
      let id = Ident.create_local (Ident.name rb.id ^ "_path") in
      let vars = List.map (fun (id, _) -> Var id) in
      let body, calls = rewrite rb id (vars captures) in
      (* A remaining use, including a partial application or an escaping
         self-reference, would need the original closure in the worker. *)
      if calls = [] || Ident.Set.mem rb.id (free_vars body) then None
      else match roots lf.params pointers calls with
        | None -> None
        (* A guard leaves a copy of the original body on the unique
           path. Never duplicate a nested function definition. *)
        | Some (_, Some _) when function_bindings lf.body <> [] -> None
        | Some (roots, guard) ->
            let borrowed = List.fold_left (fun set (id, _) -> Ident.Set.add id set) roots captures in
            let params = captures @ lf.params in
            let worker = { id; def = { lf with body; params; private_entry = true } } in
            let result = Ident.create_local "result" in
            let call = Let (result, App (Var id, vars params), Halt (Var result)) in
            let def = match guard with
              | None -> { lf with body = call; periodic_poll = false }
              | Some root ->
                  let test = Ident.create_local "shared" in
                  let body = Let (test, Ccall ("ocamlcc_arc_is_shared", [Var root]),
                                  If (Var test, call, lf.body)) in
                  { lf with body }
            in
            Some { worker; borrowed; entry = { rb with def } }
end

let recursive_borrows ~yielding ~borrowed (bindings : Anf.rec_binding list) =
  let infer f =
    List.fold_left
      (fun map (rb : Anf.rec_binding) ->
        let flags =
          if Ident.Set.mem rb.id yielding then
            borrow_flags rb.def (local_record_parameter rb.def)
          else f rb.def
        in
        Ident.Map.add rb.id flags map)
      Ident.Map.empty bindings
  in
  let rec solve assumptions =
    let known_borrow id =
      match Ident.Map.find_opt id assumptions with
      | Some _ as flags -> flags
      | None -> borrowed id
    in
    let next = infer (fun lf -> borrow_flags lf (read_only_parameters ~borrowed:known_borrow lf)) in
    if Ident.Map.equal ( = ) assumptions next then next else solve next
  in
  solve (infer (fun lf -> borrow_flags lf (pointer_parameters lf)))

let is_yielding_ccall name = (Ccalls.find name).Ccalls.yields

let operation_can_raise ~finalizers known raising = function
  | Anf.App (Var fn, args) ->
      (match Ident.Map.find_opt fn known with
       | Some arity when List.compare_length_with args arity = 0 -> Ident.Set.mem fn raising
       | _ -> true)
  | Anf.ScalarApp (fn, _, args) ->
      (match Ident.Map.find_opt fn known with
       | Some arity when List.compare_length_with args arity = 0 -> Ident.Set.mem fn raising
       | _ -> true)
  | App _ -> true
  | DirectApp (target, _) | DirectScalarApp (target, _, _, _) ->
      target.raises = May_raise || (finalizers && target.raises = Finalizer_raise)
  | Binop ((Div | Mod), _, Int n) when n <> 0 -> false
  | Binop ((Div | Mod), _, _) -> true
  | IntegerBinop (kind, (Div_int | Rem_int), _, rhs) ->
      (match Anf.integer_literal kind rhs with Some n -> n = 0L | None -> true)
  | StringGet (true, _, _)
  | BytesSet (true, _, _, _)
  | BytesGetN (true, _, _, _)
  | BytesSetN (true, _, _, _)
  | ArrayGet (true, _, _, _)
  | FloatArrayGet (true, _, _) | FloatArraySet (true, _, _, _)
  | ArraySet (true, _, _, _, _)
  | CreateBytes _ | MakeArrayInit _ ->
      true
  (* The current Bigarray helpers check bounds even for unsafe accesses. *)
  | BigarrayAccess _ | ScalarLoad _ | ScalarStore _ -> true
  | PollFinalizers | Ccall ("ocamlcc_poll_finalizers", []) -> finalizers
  | Ccall (name, _) -> (Ccalls.find name).Ccalls.raises
  | NativeCcall ({ primitive; _ }, _) -> primitive.prim_alloc
  | _ -> false

let call_can_suspend known yielding = function
  | Anf.Ccall (name, _) -> is_yielding_ccall name
  | NativeCcall ({ may_suspend; _ }, _) -> may_suspend
  | DirectApp (target, _) | DirectScalarApp (target, _, _, _) -> target.yields
  | App (Var fn, args) ->
      (match Ident.Map.find_opt fn known with
      | Some arity ->
          let supplied = List.compare_length_with args arity in
          supplied > 0 || (supplied = 0 && Ident.Set.mem fn yielding)
      | None -> true)
  | ScalarApp (fn, _, args) ->
      (match Ident.Map.find_opt fn known with
      | Some arity ->
          let supplied = List.compare_length_with args arity in
          supplied > 0 || (supplied = 0 && Ident.Set.mem fn yielding)
      | None -> true)
  | App _ -> true
  | _ -> false

let rec has_effect ~raises operation = function
  | Anf.Raise _ -> raises
  | TryWith (_, _, handler) when raises -> has_effect ~raises operation handler
  | Let (_, ce, body) | MutLet (_, ce, body) ->
      operation ce || has_effect ~raises operation body
  | expr -> Anf.exists_child (has_effect ~raises operation) expr

let can_raise_with operation = has_effect ~raises:true operation

let compute_call_info funs =
  let known =
    List.fold_left (fun acc (id, (lf : Anf.lfunction)) ->
      Ident.Map.add id (List.length lf.params) acc) Ident.Map.empty funs
  in
  let solve body_has_effect =
    let rec fix effects =
      let next = List.fold_left (fun acc (id, (lf : Anf.lfunction)) ->
        if Ident.Set.mem id acc || not (body_has_effect acc lf.body) then acc
        else Ident.Set.add id acc) effects funs
      in
      if Ident.Set.equal effects next then next else fix next
    in
    fix Ident.Set.empty
  in
  let body_raises ~finalizers raising =
    can_raise_with (operation_can_raise ~finalizers known raising) in
  let body_yields yielding = has_effect ~raises:false (call_can_suspend known yielding) in
  known, solve body_yields, solve (body_raises ~finalizers:true),
  solve (body_raises ~finalizers:false)

module Program_facts = struct
  type t = {
    pure : Ident.Set.t;
    known_funs : int Ident.Map.t;
    yielding : Ident.Set.t;
    raising : Ident.Set.t;
    ordinary_raising : Ident.Set.t;
    imm_funs : int Ident.Map.t;
    typed_imm : Ident.Set.t;
    exported : Ident.Set.t;
  }

  let analyze ~exported (prog : Anf.program) =
    let pure = Anf.pure_defs prog.code |> List.map fst |> Ident.Set.of_list in
    let funs = Anf.function_bindings prog.code in
    let known_funs, yielding, raising, ordinary_raising = compute_call_info funs in
    let typed_imm =
      Ident.Map.fold
        (fun id kind acc -> if kind = Lambda.Pintval then Ident.Set.add id acc else acc)
        prog.value_kinds Ident.Set.empty
    in
    let imm_funs = compute_imm_funs ~typed_imm ~pure funs in
    let exported =
      List.fold_left (fun ids (_, id) -> Ident.Set.add id ids) Ident.Set.empty exported
    in
    { pure; known_funs; yielding; raising; ordinary_raising; imm_funs; typed_imm; exported }

  let with_worker ~original ~worker ~arity facts =
    let inherit_effect set =
      if Ident.Set.mem original set then Ident.Set.add worker set else set
    in
    let imm_funs =
      match Ident.Map.find_opt original facts.imm_funs with
      | Some _ -> Ident.Map.add worker arity facts.imm_funs
      | None -> facts.imm_funs
    in
    { facts with
      yielding = inherit_effect facts.yielding;
      raising = inherit_effect facts.raising;
      ordinary_raising = inherit_effect facts.ordinary_raising;
      known_funs = Ident.Map.add worker arity facts.known_funs;
      pure = Ident.Set.add worker facts.pure;
      imm_funs }

  let effects facts id =
    let raises =
      if Ident.Set.mem id facts.ordinary_raising then Anf.May_raise
      else if Ident.Set.mem id facts.raising then Finalizer_raise
      else No_raise
    in
    let yields =
      not (Ident.Map.mem id facts.known_funs) || Ident.Set.mem id facts.yielding in
    yields, Ident.Map.mem id facts.imm_funs, raises
end
