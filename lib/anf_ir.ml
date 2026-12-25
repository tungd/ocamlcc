(* Administrative normal form and queries shared by its passes. *)

include Anf_types

let map_arms visit = List.map (fun (key, arm) -> key, visit arm)

let map_switch_cases visit cases =
  { cases with consts = map_arms visit cases.consts;
               blocks = map_arms visit cases.blocks;
               fail = Option.map visit cases.fail }

let rec discard_result = function
  | Halt _ -> Halt Unit
  | Let (id, ce, body) -> Let (id, ce, discard_result body)
  | MutLet (id, ce, body) -> MutLet (id, ce, discard_result body)
  | LetJoin (id, rhs, body) -> LetJoin (id, rhs, discard_result body)
  | LetRec (defs, body) -> LetRec (defs, discard_result body)
  | If (test, yes, no) -> If (test, discard_result yes, discard_result no)
  | Switch (value, ({ result_rep = None; _ } as cases)) ->
      Switch (value, map_switch_cases discard_result cases)
  | StringSwitch (value, cases, fail) ->
      StringSwitch (value, map_arms discard_result cases, Option.map discard_result fail)
  | StaticCatch (body, label, params, handler, None) ->
      StaticCatch (discard_result body, label, params, discard_result handler, None)
  | TryWith (body, exn, handler) -> TryWith (discard_result body, exn, discard_result handler)
  | expr -> expr

let constant_of_atom = function
  | Int n -> Some (C_int n)
  | Unit -> Some (C_int 0)
  | Char ch -> Some (C_char ch)
  | String s -> Some (C_string s)
  | Float f -> Some (C_float f)
  | Int32 n -> Some (C_int32 n)
  | Int64 n -> Some (C_int64 n)
  | Nativeint n -> Some (C_nativeint n)
  | ConstFloatArray fs -> Some (C_float_array fs)
  | ConstBlock (tag, fields) -> Some (C_block (tag, fields))
  | Var _ | MutVar _ | ModuleSlot _ | BorrowedField _ -> None

let rec fold_arms ~stop visit acc = function
  | [] -> acc
  | _ when stop acc -> acc
  | (_, arm) :: cases -> fold_arms ~stop visit (visit acc arm) cases

let fold_children ?(stop = fun _ -> false) visit initial = function
  | Halt _ | HaltScalar _ | StaticRaise _ | Raise _ | Unwind -> initial
  | Let (_, _, body) | MutLet (_, _, body) | LetRec (_, body)
  | For (_, _, _, _, body) | Retain (_, body) | Release (_, body)
  | ReleaseMut (_, body) | DropReuse (_, _, body) | FreeReuse (_, body)
  | ShadowPush (_, _, _, body) | ShadowPop (_, _, body) ->
      visit initial body
  | LetJoin (_, first, second) | If (_, first, second)
  | ScalarIf (_, _, first, second) | While (first, second)
  | StaticCatch (first, _, _, second, _) | TryWith (first, _, second)
  | CheckExn (_, first, second) ->
      let acc = visit initial first in
      if stop acc then acc else visit acc second
  | Switch (_, { consts; blocks; fail; _ }) ->
      let acc = fold_arms ~stop visit (fold_arms ~stop visit initial consts) blocks in
      if stop acc then acc else Option.fold ~none:acc ~some:(visit acc) fail
  | StringSwitch (_, cases, fail) ->
      let acc = fold_arms ~stop visit initial cases in
      if stop acc then acc else Option.fold ~none:acc ~some:(visit acc) fail

let exists_child predicate = fold_children ~stop:Fun.id (fun _ -> predicate) false

let iter_children visit = fold_children (fun () -> visit) ()

let function_bindings expr =
  let rec collect acc expr =
    let acc = match expr with
      | Let (id, Fun def, _) -> collect ((id, def) :: acc) def.body
      | LetRec (bindings, _) ->
          List.fold_left (fun acc { id; def } -> collect ((id, def) :: acc) def.body)
            acc bindings
      | _ -> acc
    in
    fold_children collect acc expr
  in
  collect [] expr

let integer_literal kind = function
  | Boxed_scalar (Int32 n) when kind = Lambda.Pint32 -> Some (Int64.of_int32 n)
  | Boxed_scalar (Int64 n) when kind = Lambda.Pint64 -> Some n
  | Boxed_scalar (Nativeint n) when kind = Lambda.Pnativeint -> Some (Int64.of_nativeint n)
  | _ -> None

(* Calls and allocations on the success path need the usual poll.
   Checked scalar byte accesses only allocate when they leave via a bounds
   exception. Their error continuations are still marked as raising. *)
let is_local_operation = function
  | Binop ((Div | Mod), _, Int n) -> n <> 0
  | Atom _ | Field _ | FloatField _ | SetField _ | SetFloatField _
  | StoreModuleSlot _ | IntSelect _ | Assign _ | AssignImm _
  | ImportDependency _
  | ReadScalarSlot _ | AssignScalar _
  | IntegerOfInt _ | IntOfInteger (_, Raw_scalar _)
  | ScalarValue ((Double_scalar | Integer_scalar _), Raw_scalar _)
  | ScalarValue (_, Boxed_scalar _)
  | BytesGetN (_, Raw_word _, _, _)
  | BytesSetN (_, _, _, (Int32 (Raw_scalar _) | Int64 (Raw_scalar _)))
  | Binop ((Add | Sub | Mul | And | Or | Xor | Lsl | Lsr | Asr
           | Cmp _ | Compare_ints | Isout | Compare_floats), _, _)
  | Unop ((Neg | Not | Offset _ | Isint | String_length | Array_length), _)
  | FloatBinop _ | FloatSign _ | FloatCompare _ | FloatOfInt _ | IntOfFloat _ | FloatMath _
  | IntegerBinop (_, (Add_int | Sub_int | Mul_int | And_int | Or_int | Xor_int), _, _)
  | IntegerCompare _ | IntegerNeg _ | IntegerShift _ | IntegerConvert _ | Bswap16 _
  | StringGet (false, _, _)
  | BytesSet (false, _, _, _) | ArraySet (false, _, _, _, _)
  | ArrayGet (false, (Int_array | Addr_array), _, _)
  | FloatArrayGet (false, _, _) | FloatArraySet (false, _, _, _) -> true
  | DirectApp (target, _) -> Option.is_some target.inline_leaf
  (* Generic reads can box a flat-float element. *)
  | _ -> false

let rec is_bounded_local ?backedge = function
  | Halt _ | HaltScalar _ | StaticRaise _ -> true
  | Let (id, App (Var fn, args), Halt (Var result))
    when Ident.same id result ->
      Option.fold ~none:false ~some:(fun (self, arity) ->
        Ident.same self fn && List.length args = arity) backedge
  | Let (_, ce, body) | MutLet (_, ce, body) ->
      is_local_operation ce && is_bounded_local ?backedge body
  | LetJoin (_, lhs, rhs) ->
      is_bounded_local lhs && is_bounded_local ?backedge rhs
  | If (_, lhs, rhs) | StaticCatch (lhs, _, _, rhs, None) ->
      is_bounded_local ?backedge lhs && is_bounded_local ?backedge rhs
  | ScalarIf (_, _, lhs, rhs) | StaticCatch (lhs, _, _, rhs, Some _) ->
      is_bounded_local lhs && is_bounded_local rhs
  | (Switch _ | StringSwitch _) as branch ->
      not (exists_child (fun arm -> not (is_bounded_local ?backedge arm)) branch)
  | _ -> false

let native_scalar : Primitive.native_repr -> scalar_rep option = function
  | Unboxed_float -> Some Double_scalar
  | Unboxed_integer Pint32 -> Some (Integer_scalar Pint32)
  | Unboxed_integer Pint64 -> Some (Integer_scalar Pint64)
  | Unboxed_integer Pnativeint -> Some (Integer_scalar Pnativeint)
  | Same_as_ocaml_repr | Untagged_immediate -> None

let scalar_layout = function
  | Lambda.Pbigarray_c_layout | Pbigarray_fortran_layout -> true
  | Pbigarray_unknown_layout -> false

let scalar_rep = function
  | Lambda.Pbigarray_float32 | Pbigarray_float64 -> Some Double_scalar
  | Pbigarray_int32 -> Some (Integer_scalar Pint32)
  | Pbigarray_int64 -> Some (Integer_scalar Pint64)
  | Pbigarray_native_int -> Some (Integer_scalar Pnativeint)
  | _ -> None

let rec atom_vars acc = function
  | Var id | MutVar id -> Ident.Set.add id acc
  | BorrowedField (_, owner) -> atom_vars acc owner
  | Int _ | Char _ | String _ | Float _ | Int32 _ | Int64 _ | Nativeint _
  | ConstFloatArray _ | ConstBlock _ | Unit | ModuleSlot _ ->
      acc

let scalar_operand_vars acc = function
  | Boxed_scalar a -> atom_vars acc a
  | Raw_scalar id -> Ident.Set.add id acc

let scalar_arg_vars ?(include_raw = true) acc = function
  | Boxed_arg a -> atom_vars acc a
  | Scalar_arg (_, Raw_scalar _) when not include_raw -> acc
  | Scalar_arg (_, op) -> scalar_operand_vars acc op

let byte_store_vars ?(include_raw = true) acc = function
  | Byte_store.Uint16 a -> atom_vars acc a
  | Int32 (Raw_scalar _) | Int64 (Raw_scalar _) when not include_raw -> acc
  | Int32 v | Int64 v -> scalar_operand_vars acc v

let bound_parameters (lf : lfunction) =
  List.map fst lf.params @ List.map (fun (_, (_, owner)) -> owner) lf.loop_scalars

let function_binders lf =
  Option.to_list lf.closure_owner @ bound_parameters lf

let without_binders binders variables =
  List.fold_left (fun variables id -> Ident.Set.remove id variables) variables binders

let free_in_function free_aexpr lf =
  without_binders (function_binders lf) (free_aexpr lf.body)

let cexpr_vars ?(include_raw = true) free_aexpr acc ce =
  let scalar_operand_vars acc = function
    | Raw_scalar _ when not include_raw -> acc
    | operand -> scalar_operand_vars acc operand
  in
  match ce with
  | IntegerOfInt (_, value) -> atom_vars acc value
  | IntOfInteger (_, value) | IntegerConvert (_, _, value)
  | IntegerNeg (_, value) -> scalar_operand_vars acc value
  | IntegerShift (_, _, value, count) -> scalar_operand_vars (atom_vars acc count) value
  | ScalarValue (_, a) | BoxScalar (_, a) | IntOfFloat a | FloatSign (_, a) ->
      scalar_operand_vars acc a
  | FloatOfInt a -> atom_vars acc a
  | FloatArrayGet (_, a, i) -> atom_vars (atom_vars acc a) i
  | ScalarLoad (_, a, indices) -> List.fold_left atom_vars (atom_vars acc a) indices
  | FloatArraySet (_, a, i, v) ->
      scalar_operand_vars (atom_vars (atom_vars acc a) i) v
  | ScalarStore (_, a, indices, v) ->
      scalar_operand_vars (List.fold_left atom_vars (atom_vars acc a) indices) v
  | FloatBinop (_, a, b) | FloatCompare (_, a, b) | IntegerBinop (_, _, a, b) | IntegerCompare (_, _, a, b) -> scalar_operand_vars (scalar_operand_vars acc a) b
  | FloatMath (_, args) -> List.fold_left scalar_operand_vars acc args
  | Atom a -> atom_vars acc a
  | Binop (_, a, b) | IntSelect (_, a, b) | LoopPollDue (a, b) -> atom_vars (atom_vars acc a) b
  | Unop (_, a) -> atom_vars acc a
  | MakeBlock (_, _, args) | MakeArray (_, args) ->
      List.fold_left atom_vars acc args
  | AllocReuse (reuse, _, _, args) ->
      let acc = Ident.Set.add reuse.primary (List.fold_left atom_vars acc args) in
      Option.fold ~none:acc ~some:(fun id -> Ident.Set.add id acc) reuse.fallback
  | Field (_, _, a) | FloatField (_, a) | OffsetRef (_, a) | CreateBytes a
  | Bswap16 a | BswapBint (_, a) ->
      atom_vars acc a
  | SetFloatField (_, a, v) | SetBoxedFloatField (_, a, v) ->
      scalar_operand_vars (atom_vars acc a) v
  | SetField (_, _, a, b)
  | StringGet (_, a, b)
  | BytesGetN (_, _, a, b)
  | ArrayGet (_, _, a, b)
  | MakeArrayInit (a, b) ->
      atom_vars (atom_vars acc a) b
  | BytesSetN (_, a, b, word) ->
      byte_store_vars ~include_raw (atom_vars (atom_vars acc a) b) word
  | BytesSet (_, a, b, c) | ArraySet (_, _, a, b, c) ->
      atom_vars (atom_vars (atom_vars acc a) b) c
  | App (fn, args) ->
      List.fold_left atom_vars (atom_vars acc fn) args
  | ScalarApp (fn, _, args) ->
      List.fold_left (scalar_arg_vars ~include_raw) (Ident.Set.add fn acc) args
  | Builtin (_, _, a) -> atom_vars acc a
  | StoreModuleSlot (_, a) -> atom_vars acc a
  | Recur (self, args) ->
      let acc = Option.fold ~none:acc ~some:(fun id -> Ident.Set.add id acc) self in
      List.fold_left atom_vars acc args
  | BigarrayAccess (_, args) | Ccall (_, args) | NativeCcall (_, args)
  | DirectApp (_, args) | KeepAlive args ->
      List.fold_left atom_vars acc args
  | DirectScalarApp (_, _, _, args) ->
      List.fold_left (scalar_arg_vars ~include_raw) acc args
  | GetGlobal _ | ImportDependency _ | PollFinalizers -> acc
  | Assign (id, a) | AssignImm (id, a) -> Ident.Set.add id (atom_vars acc a)
  | ReadScalarSlot (_, slot) -> Ident.Set.add slot acc
  | AssignScalar (slot, _, value) -> scalar_operand_vars (Ident.Set.add slot acc) value
  | Fun lf -> Ident.Set.union acc (free_in_function free_aexpr lf)

let rec free_vars (e : aexpr) : Ident.Set.t =
  match e with
  | Halt a -> atom_vars Ident.Set.empty a
  | HaltScalar id -> Ident.Set.singleton id
  | Let (id, ce, body) | MutLet (id, ce, body) ->
      let f_ce = cexpr_vars free_vars Ident.Set.empty ce in
      let f_body = Ident.Set.remove id (free_vars body) in
      Ident.Set.union f_ce f_body
  | LetJoin (id, rhs, body) ->
      let f_rhs = free_vars rhs in
      let f_body = Ident.Set.remove id (free_vars body) in
      Ident.Set.union f_rhs f_body
  | LetRec (bindings, body) ->
      let rec_ids =
        List.fold_left
          (fun s rb -> Ident.Set.add rb.id s)
          Ident.Set.empty bindings
      in
      let f_defs =
        List.fold_left
          (fun acc rb ->
            Ident.Set.union acc (Ident.Set.diff (free_in_function free_vars rb.def) rec_ids))
          Ident.Set.empty bindings
      in
      let f_body = Ident.Set.diff (free_vars body) rec_ids in
      Ident.Set.union f_defs f_body
  | If (c, th, el) | ScalarIf (_, c, th, el) ->
      atom_vars (Ident.Set.union (free_vars th) (free_vars el)) c
  | (Switch (s, _) | StringSwitch (s, _, _)) as expr ->
      fold_children (fun acc arm -> Ident.Set.union acc (free_vars arm))
        (atom_vars Ident.Set.empty s) expr
  | StaticCatch (body, _, binders, handler, _) ->
      Ident.Set.union (free_vars body) (without_binders binders (free_vars handler))
  | StaticRaise (_, args) ->
      List.fold_left atom_vars Ident.Set.empty args
  | While (cond, body) ->
      Ident.Set.union (free_vars cond) (free_vars body)
  | For (id, s, e, _, body) ->
      let f_b = Ident.Set.remove id (free_vars body) in
      atom_vars (atom_vars f_b s) e
  | TryWith (body, exn_id, handler) ->
      let f_h = Ident.Set.remove exn_id (free_vars handler) in
      Ident.Set.union (free_vars body) f_h
  | Raise (_, _, a) -> atom_vars Ident.Set.empty a
  | CheckExn (_, on_err, on_ok) ->
      Ident.Set.union (free_vars on_err) (free_vars on_ok)
  | Unwind -> Ident.Set.empty
  | Retain (id, body) | Release (id, body) | ReleaseMut (id, body)
  | FreeReuse (id, body) ->
      Ident.Set.add id (free_vars body)
  | DropReuse (v, tok, body) ->
      Ident.Set.add v (Ident.Set.remove tok (free_vars body))
  | ShadowPush (vars, muts, rtoks, body) ->
      let s = Ident.Set.union (free_vars body) (Ident.Set.of_list vars) in
      let s = Ident.Set.union s (Ident.Set.of_list muts) in
      Ident.Set.union s (Ident.Set.of_list rtoks)
  | ShadowPop (_, _, body) -> free_vars body

let function_free_vars = free_in_function free_vars

let parameter_free_vars lf = without_binders (bound_parameters lf) (free_vars lf.body)

module Reachable = Digraph.Reachability (Ident.Set)

let reachable_functions roots definitions =
  let definitions = List.fold_left (fun table (id, def) -> Ident.Map.add id def table)
      Ident.Map.empty definitions in
  let expand id rest =
    match Ident.Map.find_opt id definitions with
    | None -> rest
    | Some def -> Ident.Set.fold List.cons (function_free_vars def) rest
  in
  Reachable.collect ~expand (Ident.Set.elements roots)

(* Conditional tests may bind temporaries before the branch itself. *)
let rec returns_scalar = function
  | HaltScalar _ -> true
  | Let (_, _, body) | MutLet (_, _, body) | LetJoin (_, _, body) -> returns_scalar body
  | ScalarIf _ | Switch (_, { result_rep = Some _; _ })
  | StaticCatch (_, _, _, _, Some _) -> true
  | _ -> false

(* Non-capturing function definitions, in pre-order.

   A function (or a whole mutual [let rec] group) whose free variables are
   only its own parameters plus already-collected pure functions needs no
   heap closure: it is compiled as an immortal static function. Both the ARC
   pass (refcount traffic on the binding) and codegen (static definition +
   direct-call grouping) must agree on this set, so it lives here once.

   Unlike a top-level-spine-only walk, this recurses into function bodies
   and every branch/join region ([LetJoin] rhs, [If], [Switch],
   [StaticCatch], [TryWith], [While], [For], [CheckExn]) so helpers defined
   inside other functions are found too, and works on both pre-ARC and
   post-ARC ANF (instruction continuations included). *)
let pure_defs (e : aexpr) : (Ident.t * lfunction) list =
  let is_pure known (lf : lfunction) =
    Option.is_none lf.closure_owner && Ident.Set.subset (function_free_vars lf) known
  in
  let rec go known acc (e : aexpr) =
    match e with
    | Let (id, Fun lf, body) ->
        if is_pure known lf then begin
          (* [id] is an immortal static function: both nested helpers inside
             [lf.body] and subsequent bindings in [body] may call it without
             becoming heap closures. *)
          let known' = Ident.Set.add id known in
          let acc = go known' ((id, lf) :: acc) lf.body in
          go known' acc body
        end
        else
          let acc = go known acc lf.body in
          go known acc body
    | LetRec (bindings, body) ->
        let rec_ids =
          List.fold_left
            (fun s (rb : rec_binding) -> Ident.Set.add rb.id s)
            Ident.Set.empty bindings
        in
        let known_grp = Ident.Set.union rec_ids known in
        let known, acc =
          if List.for_all (fun (rb : rec_binding) -> is_pure known_grp rb.def) bindings then
            known_grp, List.fold_left (fun acc rb -> (rb.id, rb.def) :: acc) acc bindings
          else known, acc
        in
        let acc = List.fold_left (fun acc rb -> go known acc rb.def.body) acc bindings in
        go known acc body
    | expr -> fold_children (go known) acc expr
  in
  List.rev (go Ident.Set.empty [] e)

module Variables = struct
  let atom = atom_vars
  let computation = cexpr_vars
end
