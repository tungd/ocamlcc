open Anf_ir

type scalar_binding = Value of cexpr | Join of aexpr

let rec boxed_branch = function
  | Let (_, _, body) -> boxed_branch body
  | If _ | Switch (_, { result_rep = None; _ }) | StaticCatch (_, _, _, _, None) -> true
  | _ -> false

let bind_scalar_chain id binding body =
  match binding with
  | Value (BoxScalar (Double_scalar, value)) ->
      (match body with
       | Let (store, SetField (index, Lambda.Pointer, owner, Var rhs), next)
         when Ident.same id rhs && not (Ident.Set.mem id (Variables.atom Ident.Set.empty owner))
              && not (Ident.Set.mem id (free_vars next)) ->
           Let (store, SetBoxedFloatField (index, owner, value), next)
       | _ -> Let (id, BoxScalar (Double_scalar, value), body))
  | Value ce -> Let (id, ce, body)
  | Join rhs -> LetJoin (id, rhs, body)

let map_scalar_operands ~float_fields ~byte_stores map ce =
  let float = map Double_scalar in
  let integer kind = map (Integer_scalar kind) in
  match ce with
  | AssignScalar (slot, rep, v) -> AssignScalar (slot, rep, map rep v)
  | ScalarValue (rep, v) -> ScalarValue (rep, map rep v)
  | BoxScalar (rep, v) -> BoxScalar (rep, map rep v)
  | ScalarStore (access, arr, indices, v) ->
      let rep = Option.get (scalar_rep access.kind) in
      ScalarStore (access, arr, indices, map rep v)
  | SetFloatField (index, owner, v) when float_fields -> SetFloatField (index, owner, float v)
  | SetBoxedFloatField (index, owner, v) when float_fields ->
      SetBoxedFloatField (index, owner, float v)
  | BytesSetN (safe, bytes, index, Int32 v) when byte_stores ->
      BytesSetN (safe, bytes, index, Int32 (integer Pint32 v))
  | BytesSetN (safe, bytes, index, Int64 v) when byte_stores ->
      BytesSetN (safe, bytes, index, Int64 (integer Pint64 v))
  | FloatBinop (op, lhs, rhs) -> FloatBinop (op, float lhs, float rhs)
  | FloatMath (sym, args) -> FloatMath (sym, List.map float args)
  | FloatCompare (op, lhs, rhs) -> FloatCompare (op, float lhs, float rhs)
  | FloatSign (op, v) -> FloatSign (op, float v)
  | IntOfFloat v -> IntOfFloat (float v)
  | FloatArraySet (safe, arr, index, v) -> FloatArraySet (safe, arr, index, float v)
  | ScalarApp (fn, sig_, args) ->
      ScalarApp (fn, sig_, List.map (function
        | Scalar_arg (rep, op) -> Scalar_arg (rep, map rep op)
        | Boxed_arg _ as arg -> arg) args)
  | DirectScalarApp (target, sym, sig_, args) ->
      DirectScalarApp (target, sym, sig_, List.map (function
        | Scalar_arg (rep, op) -> Scalar_arg (rep, map rep op)
        | Boxed_arg _ as arg -> arg) args)
  | IntegerBinop (kind, op, lhs, rhs) -> IntegerBinop (kind, op, integer kind lhs, integer kind rhs)
  | IntegerCompare (kind, op, lhs, rhs) -> IntegerCompare (kind, op, integer kind lhs, integer kind rhs)
  | IntOfInteger (kind, v) -> IntOfInteger (kind, integer kind v)
  | IntegerConvert (src, dst, v) -> IntegerConvert (src, dst, integer src v)
  | IntegerNeg (kind, v) -> IntegerNeg (kind, integer kind v)
  | IntegerShift (kind, op, v, count) -> IntegerShift (kind, op, integer kind v, count)
  | ce -> ce

(* Walk backwards from scalar consumers. Uses that cross a control-flow
   boundary or need an OCaml value keep the binding boxed. Conflicting
   scalar representations are recorded as a present demand with no choice. *)
let rec specialize_scalar_chain bindings tail =
  let demand rep vars = function
    | Boxed_scalar (Var id) ->
        Ident.Map.update id (function
          | None -> Some (Some rep)
          | Some previous -> Some (if previous = Some rep then previous else None)) vars
    | Boxed_scalar _ | Raw_scalar _ -> vars
  in
  let select (boxed, scalar, raw, code) (id, binding) =
    let wanted =
      if Ident.Set.mem id boxed then None
      else Option.join (Ident.Map.find_opt id scalar)
    in
    let binding, raw =
      match wanted, binding with
      | Some rep, Value (BoxScalar (actual, value)) when rep = actual ->
          Value (ScalarValue (rep, value)), Ident.Set.add id raw
      | Some rep, Value (Atom value) ->
          Value (ScalarValue (rep, Boxed_scalar value)), Ident.Set.add id raw
      | Some rep, Value (BigarrayAccess
          (({ operation = `Get; rank = (1 | 2 | 3); kind; layout; _ } as access), arr :: indices))
        when scalar_layout layout && scalar_rep kind = Some rep && List.length indices = access.rank ->
          Value (ScalarLoad (access, arr, indices)), Ident.Set.add id raw
      | Some rep, Join rhs ->
          Join (specialize_branch rep rhs), Ident.Set.add id raw
      | _ -> binding, raw
    in
    let boxed = Ident.Set.remove id boxed and scalar = Ident.Map.remove id scalar in
    let boxed, scalar =
      match binding with
      | Value ce ->
          let scalar = ref scalar in
          (* Only ordinary OCaml operands constrain the binding to stay boxed. *)
          let record rep operand =
            scalar := demand rep !scalar operand;
            Boxed_scalar Unit
          in
          let ordinary = map_scalar_operands ~float_fields:true ~byte_stores:true record ce in
          Variables.computation free_vars boxed ordinary, !scalar
      | Join rhs -> Ident.Set.union boxed (free_vars rhs), scalar
    in
    boxed, scalar, raw, (id, binding) :: code
  in
  let _, _, raw, code =
    List.fold_left select (free_vars tail, Ident.Map.empty, Ident.Set.empty, []) bindings
  in
  let operand = function
    | Boxed_scalar (Var id) when Ident.Set.mem id raw -> Raw_scalar id
    | v -> v
  in
  List.fold_right (fun (id, binding) body ->
    let binding =
      match binding with
      | Value ce ->
          Value (map_scalar_operands ~float_fields:false ~byte_stores:true (fun _ -> operand) ce)
      | Join _ -> binding
    in
    bind_scalar_chain id binding body) code tail

and specialize_branch rep = function
  | Let (id, ce, body) -> Let (id, ce, specialize_branch rep body)
  | If (cond, yes, no) ->
      ScalarIf (rep, cond, specialize_scalar_arm rep [] yes, specialize_scalar_arm rep [] no)
  | Switch (scrutinee, cases) ->
      let cases = map_switch_cases (specialize_scalar_arm rep []) cases in
      Switch (scrutinee, { cases with result_rep = Some rep })
  | StaticCatch (body, label, params, handler, _) ->
      StaticCatch (specialize_scalar_arm rep [] body, label, params,
                   specialize_scalar_arm rep [] handler, Some rep)
  | _ -> assert false

and specialize_scalar_arm rep bindings = function
  | Let (id, ce, body) -> specialize_scalar_arm rep ((id, Value ce) :: bindings) body
  | LetJoin (id, rhs, body) when boxed_branch rhs ->
      specialize_scalar_arm rep ((id, Join rhs) :: bindings) body
  | MutLet (id, ce, body) ->
      specialize_scalar_chain bindings (MutLet (id, ce, specialize_scalar_arm rep [] body))
  | LetJoin (id, rhs, body) ->
      specialize_scalar_chain bindings (LetJoin (id, rhs, specialize_scalar_arm rep [] body))
  | LetRec (defs, body) ->
      specialize_scalar_chain bindings (LetRec (defs, specialize_scalar_arm rep [] body))
  | Halt value ->
      let id = Ident.create_local "scalar" in
      let bindings = (id, Value (ScalarValue (rep, Boxed_scalar value))) :: bindings in
      specialize_scalar_chain bindings (HaltScalar id)
  | (StaticRaise _ | Raise _) as exit -> specialize_scalar_chain bindings exit
  | branch when boxed_branch branch ->
      let id = Ident.create_local "scalar" in
      let tail = LetJoin (id, specialize_branch rep branch, HaltScalar id) in
      specialize_scalar_chain bindings tail
  | expr ->
      (* A complex arm computes an ordinary OCaml value before unboxing. *)
      let boxed = Ident.create_local "boxed_arm" in
      let raw = Ident.create_local "scalar" in
      let tail = LetJoin (boxed, expr,
                          Let (raw, ScalarValue (rep, Boxed_scalar (Var boxed)), HaltScalar raw)) in
      specialize_scalar_chain bindings tail

(* A raw backedge is only emitted when every occurrence of the function
   rewrites to a jump and the selected inputs have exclusively scalar uses.
   The public entry and all results use the ordinary boxed calling convention. *)
let map_loop_children visit ~tail = function
  | Let (id, ce, body) -> Let (id, ce, visit ~tail body)
  | MutLet (id, ce, body) -> MutLet (id, ce, visit ~tail body)
  | LetJoin (id, rhs, body) -> LetJoin (id, visit ~tail:false rhs, visit ~tail body)
  | LetRec (defs, body) -> LetRec (defs, visit ~tail body)
  | If (cond, yes, no) -> If (cond, visit ~tail yes, visit ~tail no)
  | ScalarIf (rep, cond, yes, no) ->
      ScalarIf (rep, cond, visit ~tail:false yes, visit ~tail:false no)
  | Switch (value, cases) ->
      Switch (value, map_switch_cases (visit ~tail) cases)
  | StringSwitch (value, cases, fail) ->
      StringSwitch (value, map_arms (visit ~tail) cases,
                    Option.map (visit ~tail) fail)
  | StaticCatch (body, label, params, handler, rep) ->
      let tail = tail && Option.is_none rep in
      StaticCatch (visit ~tail body, label, params, visit ~tail handler, rep)
  | TryWith (body, exn, handler) ->
      TryWith (visit ~tail:false body, exn, visit ~tail:false handler)
  | While (cond, body) -> While (visit ~tail:false cond, visit ~tail:false body)
  | For (id, start, stop, dir, body) -> For (id, start, stop, dir, visit ~tail:false body)
  | expr -> expr

let scalarize_loop specialize (rb : rec_binding) =
  let lf = rb.def in
  let reps =
    List.map (fun (_, kind) ->
      match kind with
      | Lambda.Pfloatval -> Some Double_scalar
      | Pboxedintval kind -> Some (Integer_scalar kind)
      | _ -> None) lf.params
  in
  let loop_scalars =
    List.filter_map Fun.id
      (List.map2 (fun (id, _) rep ->
        Option.map (fun rep -> id, (rep, Ident.create_local "loop_box")) rep) lf.params reps)
  in
  if loop_scalars = [] || not (Ident.Set.mem rb.id (free_vars lf.body)) then None
  else
    let exception Boxed_use in
    let raw_ids = Ident.Set.of_list (List.map fst loop_scalars) in
    let raw_rep id = Option.map fst (List.assoc_opt id loop_scalars) in
    let owners = List.map (fun (_, (_, owner)) -> Var owner) loop_scalars in
    let keep_alive body = Let (Ident.create_local "keep", KeepAlive owners, body) in
    let found = ref false in
    let rec prepare ~tail expr =
      match expr with
      | Let (id, App (Var fn, args), Halt (Var result))
        when tail && Ident.same rb.id fn && Ident.same id result
             && List.length args = List.length reps ->
          found := true;
          let args = List.map2 (fun rep arg ->
            match rep with
            | None -> arg, None
            | Some rep ->
                let raw = Ident.create_local "loop_scalar" in
                Var raw, Some (raw, ScalarValue (rep, Boxed_scalar arg))) reps args
          in
          List.fold_right (fun (_, binding) body ->
            match binding with
            | None -> body
            | Some (raw, ce) -> Let (raw, ce, body))
            args (Let (id, Recur (None, List.map fst args), Halt (Var result)))
      | Halt (Var id) when tail ->
          keep_alive (match List.assoc_opt id loop_scalars with
          | None -> expr
          | Some (rep, owner) ->
              let boxed = Ident.create_local "loop_result" in
              If (Var owner, Halt (Var owner),
                  Let (boxed, BoxScalar (rep, Raw_scalar id), Halt (Var boxed))))
      | Halt _ when tail -> keep_alive expr
      | expr -> map_loop_children prepare ~tail expr
    in
    let scalar_operand rep = function
      | Boxed_scalar (Var id) when raw_rep id = Some rep -> Raw_scalar id
      | operand -> operand
    in
    let check_ids uses =
      if not (Ident.Set.disjoint raw_ids uses) then raise Boxed_use
    in
    let check_atom value = check_ids (Variables.atom Ident.Set.empty value) in
    let rewrite_ce ce =
      let ce = map_scalar_operands ~float_fields:true ~byte_stores:false scalar_operand ce in
      check_ids (Variables.computation ~include_raw:false free_vars Ident.Set.empty ce);
      ce
    in
    (* The scalar pass has decided whether a backedge input still has an
       observable box. Keep that box as an owner when present. *)
    let boxes = Hashtbl.create 8 in
    let box_for_operand = function
      | Boxed_scalar value -> Some value
      | Raw_scalar value ->
          (match List.assoc_opt value loop_scalars with
          | Some (_, owner) -> Some (Var owner)
          | None -> Option.value ~default:(Some Unit) (Hashtbl.find_opt boxes value))
    in
    let rec validate ~tail expr =
      match expr with
      | Let (id, Recur (_, args), body) ->
          List.iter check_atom args;
          let backedge_boxes =
            List.filter_map Fun.id (List.map2 (fun rep arg ->
              match rep, arg with
              | None, _ -> None
              | Some _, Var arg ->
                  (match Hashtbl.find boxes arg with
                  | Some value -> Some value
                  | None -> raise Boxed_use)
              | Some _, _ -> assert false) reps args)
          in
          keep_alive (Let (id, Recur (Some rb.id, args @ backedge_boxes), body))
      | Let (id, ce, body) ->
          let ce = rewrite_ce ce in
          (match ce with
          | ScalarValue (_, value) -> Hashtbl.add boxes id (box_for_operand value)
          | _ -> ());
          Let (id, ce, validate ~tail body)
      | LetJoin (id, rhs, body) when returns_scalar rhs ->
          Hashtbl.add boxes id None;
          LetJoin (id, validate ~tail:false rhs, validate ~tail body)
      | MutLet (id, ce, body) -> MutLet (id, rewrite_ce ce, validate ~tail body)
      | expr ->
          (match expr with
          | Halt value | Raise (_, _, value) | If (value, _, _) | ScalarIf (_, value, _, _)
          | Switch (value, _) | StringSwitch (value, _, _) -> check_atom value
          | StaticRaise (_, args) -> List.iter check_atom args
          | For (_, first, last, _, _) -> List.iter check_atom [first; last]
          | LetRec (defs, _) ->
              List.iter (fun (rb : rec_binding) -> check_ids (free_vars rb.def.body)) defs
          | _ -> ());
          map_loop_children validate ~tail expr
    in
    let body = prepare ~tail:true lf.body in
    if not !found || Ident.Set.mem rb.id (free_vars body) then None
    else
      match validate ~tail:true (specialize body) with
      | body -> Some { lf with body; loop_scalars }
      | exception Boxed_use -> None

let with_entry_poll lf =
  let bounded expr = is_bounded_local expr in
  if bounded lf.body then lf
  else if lf.periodic_poll || lf.loop_scalars <> [] then
    { lf with body = Let (Ident.create_local "poll", PollFinalizers, lf.body) }
  else
    let is_imm_local = function
      | Atom (Var _ | Int _ | Char _ | Unit)
      | Field (_, Immediate_field, _)
      | Binop ((Add | Sub | Mul | And | Or | Xor | Lsl | Lsr | Asr | Cmp _ | Compare_ints | Isout), _, _)
      | Unop ((Neg | Not | Offset _ | Isint | String_length | Array_length), _)
      | IntSelect _
      | FloatField _ | FloatBinop _ | FloatSign _ | FloatCompare _ | FloatOfInt _ | IntOfFloat _
      | IntegerOfInt _ | IntOfInteger _ | IntegerConvert _ | IntegerNeg _ | IntegerShift _ | IntegerCompare _
      | IntegerBinop (_, (Add_int | Sub_int | Mul_int | And_int | Or_int | Xor_int), _, _)
      | ScalarValue _ | Bswap16 _
      | StringGet (false, _, _) | ArrayGet (false, Int_array, _, _) | BytesGetN (false, _, _, _) -> true
      | Binop ((Div | Mod), _, Int n) -> n <> 0
      | _ -> false
    in
    let rec sink expr =
      match expr with
      | Let (id, ce, body) when is_imm_local ce ->
          Option.map (fun body -> Let (id, ce, body)) (sink body)
      | If (cond, yes, no) -> (
          match bounded yes, bounded no with
          | true, false -> Some (If (cond, yes, place no))
          | false, true -> Some (If (cond, place yes, no))
          | _ -> None)
      | Switch (scrut, sw) ->
          let count_arm acc (_, arm) = if bounded arm then acc else acc + 1 in
          let non_bounded =
            List.fold_left count_arm
              (List.fold_left count_arm
                 (match sw.fail with Some f when not (bounded f) -> 1 | _ -> 0)
                 sw.consts)
              sw.blocks
          in
          if non_bounded = 1 then
            let place_arm ((k, arm) as pair) = if bounded arm then pair else k, place arm in
            Some (Switch (scrut, {
              sw with
              consts = List.map place_arm sw.consts;
              blocks = List.map place_arm sw.blocks;
              fail = Option.map (fun arm -> if bounded arm then arm else place arm) sw.fail;
            }))
          else None
      | _ -> None
    and place expr =
      match sink expr with
      | Some sunk -> sunk
      | None -> Let (Ident.create_local "poll", PollFinalizers, expr)
    in
    { lf with body = place lf.body }

type worker_env = {
  enable_scalar_workers : bool;
  exported : Ident.Set.t;
  exported_workers : (Ident.t * scalar_signature) Ident.Map.t ref;
  known_pure : Ident.Set.t;
  scalar_funs : (Ident.t * scalar_signature) Ident.Map.t;
}

let scalar_args_of_atoms param_reps args =
  List.map2 (fun rep a ->
    match rep with
    | None -> Boxed_arg a
    | Some r -> Scalar_arg (r, Boxed_scalar a)) param_reps args

let direct_scalar_call target args =
  match target with
  | { scalar_entry = Some (sym, sig_); inline_leaf = None; _ }
    when List.compare_lengths sig_.param_reps args = 0 ->
      let args = scalar_args_of_atoms sig_.param_reps args in
      Some (DirectScalarApp (target, sym, sig_, args), sig_.return_rep)
  | _ -> None

(* Scalar chains stop at joins. Across a whole function an immutable double
   can still stay raw if every use is numeric. A boxed use on any path,
   including a closure capture, disqualifies the binding on all paths. *)
let unboxed_doubles ?(before_specialization = false) initial expr =
  let candidates = ref initial in
  let exclude ids = candidates := Ident.Set.diff !candidates ids in
  let exclude_atom value = exclude (Variables.atom Ident.Set.empty value) in
  let scalar_operand rep = function
    | Boxed_scalar (Var v) when rep = Double_scalar -> Raw_scalar v
    | operand -> operand
  in
  let rec visit expr =
    (match expr with
     | Let (id, BoxScalar (Double_scalar, _), _) when not before_specialization ->
         candidates := Ident.Set.add id !candidates
     | _ -> ());
    if not (Ident.Set.is_empty !candidates) then (
      match expr with
      | Halt value | Raise (_, _, value) | If (value, _, _) | ScalarIf (_, value, _, _)
      | Switch (value, _) | StringSwitch (value, _, _) -> exclude_atom value
      | HaltScalar v -> candidates := Ident.Set.remove v !candidates
      | StaticRaise (_, args) -> List.iter exclude_atom args
      | For (_, first, last, _, _) -> exclude_atom first; exclude_atom last
      | Let (_, ce, _) | MutLet (_, ce, _) ->
          let ce = match ce with
            | DirectApp (target, args) when before_specialization ->
                Option.fold ~none:ce ~some:fst (direct_scalar_call target args)
            | _ -> ce
          in
          let ce = map_scalar_operands ~float_fields:true ~byte_stores:false scalar_operand ce in
          exclude (Variables.computation ~include_raw:false free_vars Ident.Set.empty ce)
      | LetRec (defs, _) ->
          List.iter (fun (rb : rec_binding) -> exclude (function_free_vars rb.def)) defs
      | _ -> ());
    if not before_specialization || not (Ident.Set.is_empty !candidates) then
      iter_children visit expr
  in
  visit expr;
  !candidates

let replace_doubles ids expr =
  if Ident.Set.is_empty ids then expr
  else
    let scalar_operand rep = function
      | Boxed_scalar (Var v) when rep = Double_scalar && Ident.Set.mem v ids -> Raw_scalar v
      | operand -> operand
    in
    let rewrite = map_scalar_operands ~float_fields:true ~byte_stores:false scalar_operand in
    let rec walk ~tail = function
      | Let (id, BoxScalar (Double_scalar, value), body) when Ident.Set.mem id ids ->
          Let (id, rewrite (ScalarValue (Double_scalar, value)), walk ~tail body)
      | Let (id, ce, body) -> Let (id, rewrite ce, walk ~tail body)
      | MutLet (id, ce, body) -> MutLet (id, rewrite ce, walk ~tail body)
      | expr -> map_loop_children walk ~tail expr
    in
    walk ~tail:false expr

let analyze_fun_uses ~is_pure fn arity expr =
  let calls = ref [] and escapes = ref false in
  let check_atom a =
    if Ident.Set.mem fn (Variables.atom Ident.Set.empty a) then escapes := true
  in
  let rec walk_aexpr expr =
    match expr with
    | Halt value | Raise (_, _, value) -> check_atom value
    | HaltScalar _ | Unwind -> ()
    | StaticRaise (_, args) -> List.iter check_atom args
    | (If (value, _, _) | ScalarIf (_, value, _, _)
      | Switch (value, _) | StringSwitch (value, _, _)) as branch ->
        check_atom value;
        iter_children walk_aexpr branch
    | For (_, first, last, _, body) ->
        check_atom first;
        check_atom last;
        walk_aexpr body
    | Let (id, ce, body) ->
        walk_ce (Some (id, body)) ce;
        walk_aexpr body
    | MutLet (_, ce, body) ->
        walk_ce None ce;
        walk_aexpr body
    | LetRec (defs, body) ->
        List.iter (fun (rb : rec_binding) ->
          if not is_pure && Ident.Set.mem fn (function_free_vars rb.def) then escapes := true;
          walk_aexpr rb.def.body) defs;
        walk_aexpr body
    | e -> iter_children walk_aexpr e
  and walk_ce result = function
    | App (Var callee, args) when Ident.same callee fn && List.length args = arity ->
        calls := result :: !calls;
        List.iter check_atom args
    | ScalarApp (callee, _, args) when Ident.same callee fn && List.length args = arity ->
        calls := None :: !calls;
        List.iter (function
          | Boxed_arg a | Scalar_arg (_, Boxed_scalar a) -> check_atom a
          | Scalar_arg (_, Raw_scalar _) -> ()) args
    | Fun inner ->
        if not is_pure && Ident.Set.mem fn (function_free_vars inner) then escapes := true;
        walk_aexpr inner.body
    | ce ->
        if Ident.Set.mem fn (Variables.computation free_vars Ident.Set.empty ce) then escapes := true
  in
  walk_aexpr expr;
  !calls, !escapes

let wrap_scalar_entry worker sig_ (lf : lfunction) =
  let fresh_params = List.map (fun (id, kind) -> Ident.rename id, kind) lf.params in
  let unboxed =
    List.map2 (fun (pid, _) rep ->
      match rep with
      | None -> None, Boxed_arg (Var pid)
      | Some r ->
          let raw = Ident.create_local "wrap_arg" in
          Some (raw, ScalarValue (r, Boxed_scalar (Var pid))), Scalar_arg (r, Raw_scalar raw))
      fresh_params sig_.param_reps
  in
  let sargs = List.map snd unboxed in
  let call_tail =
    let res = Ident.create_local "wrap_res" in
    match sig_.return_rep with
    | Some rep ->
        let boxed = Ident.create_local "wrap_box" in
        Let (res, ScalarApp (worker, sig_, sargs),
          Let (boxed, BoxScalar (rep, Raw_scalar res), Halt (Var boxed)))
    | None ->
        Let (res, ScalarApp (worker, sig_, sargs), Halt (Var res))
  in
  let body =
    List.fold_right (fun (binding, _) rest ->
      match binding with
      | None -> rest
      | Some (raw, ce) -> Let (raw, ce, rest))
      unboxed call_tail
  in
  with_entry_poll
    { params = fresh_params;
      return = lf.return;
      private_entry = false;
      closure_owner = None;
      periodic_poll = false;
      loop_scalars = [];
      scalar_params = [];
      return_scalar = None;
      body }

(* A scalar worker discards the result's box, so it may only do so when
   no other observer can retain that identity. Prove freshness along each
   normal return path; calls, parameters and reads offer no such proof. *)
let returns_fresh_float body =
  let forget_computation fresh ce =
    Ident.Set.diff fresh (Variables.computation free_vars Ident.Set.empty ce)
  in
  let rec check fresh = function
    | Halt (Var id) -> Ident.Set.mem id fresh
    | Raise _ | StaticRaise _ | Unwind -> true
    | Let (id, ce, body) ->
        let fresh = forget_computation fresh ce in
        let fresh = match ce with
          | BoxScalar (Double_scalar, _) -> Ident.Set.add id fresh
          | _ -> fresh
        in
        check fresh body
    | MutLet (_, ce, body) -> check (forget_computation fresh ce) body
    | LetJoin (id, rhs, body) ->
        let fresh = Ident.Set.diff fresh (free_vars rhs) in
        let fresh =
          if check Ident.Set.empty rhs then Ident.Set.add id fresh else fresh
        in
        check fresh body
    | LetRec (defs, body) ->
        let fresh = List.fold_left (fun fresh (binding : rec_binding) ->
          Ident.Set.diff fresh (function_free_vars binding.def)) fresh defs in
        check fresh body
    | (If (test, _, _) | Switch (test, _) | StringSwitch (test, _, _)) as branch ->
        let fresh = Ident.Set.diff fresh (Variables.atom Ident.Set.empty test) in
        not (exists_child (fun arm -> not (check fresh arm)) branch)
    | StaticCatch (body, _, _, handler, None) | TryWith (body, _, handler) ->
        check fresh body && check (Ident.Set.diff fresh (free_vars body)) handler
    | _ -> false
  in
  check Ident.Set.empty body

let rec specialize_scalar_bindings env = function
  | Let _ as expr -> specialize_let_chain env [] expr
  | LetJoin (_, rhs, _) as expr when boxed_branch rhs ->
      specialize_let_chain env [] expr
  | LetRec (defs, body) ->
      let rec_ids = List.fold_left (fun acc (rb : rec_binding) -> Ident.Set.add rb.id acc) Ident.Set.empty defs in
      let all_pure =
        let allowed = Ident.Set.union rec_ids env.known_pure in
        List.for_all (fun (rb : rec_binding) ->
          Option.is_none rb.def.closure_owner && Ident.Set.subset (function_free_vars rb.def) allowed) defs
      in
      let inner_env = if all_pure then { env with known_pure = Ident.Set.union rec_ids env.known_pure } else env in
      let defs =
        match defs with
        | [rb] ->
            let def = match scalarize_loop (specialize_scalar_bindings inner_env) rb with
              | Some def -> with_entry_poll def
              | None -> specialize_scalar_function inner_env rb.def
            in
            [{ rb with def }]
        | _ -> List.map (fun rb -> { rb with def = specialize_scalar_function inner_env rb.def }) defs
      in
      LetRec (defs, specialize_scalar_bindings inner_env body)
  | MutLet (id, (DirectApp (target, args) as ce), body) when env.enable_scalar_workers ->
      let body = specialize_scalar_bindings env body in
      (match direct_scalar_call target args with
      | Some (call, Some rep) ->
          let raw = Ident.create_local "scalar_call" in
          Let (raw, call, MutLet (id, BoxScalar (rep, Raw_scalar raw), body))
      | Some (call, None) -> MutLet (id, call, body)
      | None -> MutLet (id, ce, body))
  | MutLet (id, App (Var fn, args), body) when env.enable_scalar_workers ->
      (match Ident.Map.find_opt fn env.scalar_funs with
      | Some (worker, sig_) when List.compare_lengths sig_.param_reps args = 0 ->
          let sargs = scalar_args_of_atoms sig_.param_reps args in
          let body = specialize_scalar_bindings env body in
          (match sig_.return_rep with
          | Some rep ->
              let raw = Ident.create_local "scalar_call" in
              Let (raw, ScalarApp (worker, sig_, sargs),
                MutLet (id, BoxScalar (rep, Raw_scalar raw), body))
          | None ->
              MutLet (id, ScalarApp (worker, sig_, sargs), body))
      | _ -> MutLet (id, App (Var fn, args), specialize_scalar_bindings env body))
  | expr -> map_loop_children (fun ~tail:_ -> specialize_scalar_bindings env) ~tail:false expr

and specialize_scalar_def ?(numeric_results = fun () -> false) env lf =
  let body = specialize_scalar_bindings env lf.body in
  let return_rep =
    if lf.return = Lambda.Pfloatval && (returns_fresh_float body || numeric_results ())
    then Some Double_scalar else None
  in
  let body =
    match return_rep with
    | Some rep -> specialize_scalar_arm rep [] body
    | None -> body
  in
  let doubles = List.fold_left (fun ids (id, kind) ->
    if kind = Lambda.Pfloatval then Ident.Set.add id ids else ids)
    Ident.Set.empty lf.params in
  let unboxed = unboxed_doubles doubles body in
  let param_reps = List.map (fun (pid, _) ->
    if Ident.Set.mem pid unboxed then Some Double_scalar else None) lf.params in
  if not (List.exists Option.is_some param_reps || Option.is_some return_rep) then None
  else
    let body = replace_doubles unboxed body in
    let scalar_params =
      List.filter_map (fun ((pid, _), rep) -> Option.map (fun r -> pid, r) rep)
        (List.combine lf.params param_reps)
    in
    let sig_ = { param_reps; return_rep } in
    Some (with_entry_poll { lf with scalar_params; return_scalar = return_rep; body }, sig_)

and specialize_let_chain env bindings = function
  | Let (fn, Fun lf, body) ->
      let can_specialize =
        env.enable_scalar_workers && lf.loop_scalars = [] && lf.scalar_params = []
        && lf.return_scalar = None && lf.params <> []
      in
      let is_pure =
        Option.is_none lf.closure_owner
        && Ident.Set.subset (function_free_vars lf) env.known_pure
      in
      let is_exported = Ident.Set.mem fn env.exported in
      let arity = List.length lf.params in
      let calls, escapes =
        if can_specialize then analyze_fun_uses ~is_pure fn arity body else [], true
      in
      let in_place = can_specialize && not is_exported && calls <> [] && not escapes in
      let worker_pair = can_specialize && is_pure && (is_exported || (calls <> [] && escapes)) in
      if in_place then
        let numeric_results () =
          List.for_all (function
            | Some (result, next) ->
                let result_id = Ident.Set.singleton result in
                Ident.Set.mem result (unboxed_doubles ~before_specialization:true result_id next)
            | None -> false) calls
        in
        match specialize_scalar_def ~numeric_results env lf with
        | Some (lf', sig_) ->
            let env_body =
              { env with
                known_pure = if is_pure then Ident.Set.add fn env.known_pure else env.known_pure;
                scalar_funs = Ident.Map.add fn (fn, sig_) env.scalar_funs }
            in
            specialize_let_chain env_body ((fn, Value (Fun lf')) :: bindings) body
        | None ->
            let lf' = specialize_scalar_function env lf in
            let env_body =
              if is_pure then { env with known_pure = Ident.Set.add fn env.known_pure } else env
            in
            specialize_let_chain env_body ((fn, Value (Fun lf')) :: bindings) body
      else if worker_pair then
        match specialize_scalar_def env lf with
        | Some (lf_worker, sig_) ->
            let worker = Ident.create_local (Ident.name fn ^ "_scalar") in
            let lf_worker = { lf_worker with private_entry = not is_exported } in
            let lf_wrapper = wrap_scalar_entry worker sig_ lf in
            if is_exported then
              env.exported_workers := Ident.Map.add fn (worker, sig_) !(env.exported_workers);
            let env_body =
              { env with
                known_pure = Ident.Set.add fn (Ident.Set.add worker env.known_pure);
                scalar_funs = Ident.Map.add fn (worker, sig_) env.scalar_funs }
            in
            specialize_let_chain env_body
              ((fn, Value (Fun lf_wrapper)) :: (worker, Value (Fun lf_worker)) :: bindings) body
        | None ->
            let lf' = specialize_scalar_function env lf in
            let env_body =
              if is_pure then { env with known_pure = Ident.Set.add fn env.known_pure } else env
            in
            specialize_let_chain env_body ((fn, Value (Fun lf')) :: bindings) body
      else
        let lf' = specialize_scalar_function env lf in
        let env_body =
          if is_pure then { env with known_pure = Ident.Set.add fn env.known_pure } else env
        in
        specialize_let_chain env_body ((fn, Value (Fun lf')) :: bindings) body
  | Let (id, (DirectApp (target, args) as ce), body) when env.enable_scalar_workers ->
      (match direct_scalar_call target args with
      | Some (call, Some rep) ->
          let raw = Ident.create_local "scalar_call" in
          specialize_let_chain env
            ((id, Value (BoxScalar (rep, Raw_scalar raw))) :: (raw, Value call) :: bindings) body
      | Some (call, None) -> specialize_let_chain env ((id, Value call) :: bindings) body
      | None -> specialize_let_chain env ((id, Value ce) :: bindings) body)
  | Let (id, App (Var fn, args), body)
    when env.enable_scalar_workers
         && Option.is_some (Ident.Map.find_opt fn env.scalar_funs) ->
      let worker, sig_ = Ident.Map.find fn env.scalar_funs in
      if List.compare_lengths sig_.param_reps args = 0 then
        let sargs = scalar_args_of_atoms sig_.param_reps args in
        match sig_.return_rep with
        | Some rep ->
            let raw = Ident.create_local "scalar_call" in
            specialize_let_chain env
              ((id, Value (BoxScalar (rep, Raw_scalar raw)))
               :: (raw, Value (ScalarApp (worker, sig_, sargs))) :: bindings)
              body
        | None ->
            specialize_let_chain env ((id, Value (ScalarApp (worker, sig_, sargs))) :: bindings) body
      else
        specialize_let_chain env ((id, Value (App (Var fn, args))) :: bindings) body
  | Let (id, ce, body) ->
      specialize_let_chain env ((id, Value ce) :: bindings) body
  | LetJoin (id, rhs, body) when boxed_branch rhs ->
      let rhs = specialize_scalar_bindings env rhs in
      specialize_let_chain env ((id, Join rhs) :: bindings) body
  | tail ->
      let tail = specialize_scalar_bindings env tail in
      if List.exists (function
        | _, Value (BoxScalar _ | AssignScalar _ | ScalarStore _ | FloatBinop _ | FloatMath _ | IntegerBinop _
                   | ScalarApp _ | DirectScalarApp _
                   | BytesSetN (_, _, _, (Int32 _ | Int64 _))
                   | ScalarValue _ | IntegerCompare _ | IntOfInteger _
                   | FloatCompare _ | IntOfFloat _ | FloatArraySet _ | SetFloatField _ | SetBoxedFloatField _) -> true
        | _ -> false) bindings
      then specialize_scalar_chain bindings tail
      else List.fold_left (fun body (id, binding) -> bind_scalar_chain id binding body) tail bindings

and specialize_scalar_function env lf =
  let body = specialize_scalar_bindings env lf.body in
  let body =
    if env.enable_scalar_workers then replace_doubles (unboxed_doubles Ident.Set.empty body) body
    else body
  in
  with_entry_poll { lf with body }

let run ?(exported = []) ?(enable_scalar_workers = false) program =
  let exported_workers = ref Ident.Map.empty in
  let env =
    { enable_scalar_workers;
      exported = Ident.Set.of_list exported;
      exported_workers;
      known_pure = Ident.Set.empty;
      scalar_funs = Ident.Map.empty }
  in
  let code = specialize_scalar_bindings env program.code in
  { program with code; scalar_workers = !(env.exported_workers) }
