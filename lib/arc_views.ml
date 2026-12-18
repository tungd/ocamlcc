(* Local borrowed views and reconstruction of ownership continuations. *)

open Arc_analysis

let can_borrow_arguments ~is_immediate ~is_borrowed live flags args =
  let valid borrow a =
    not borrow || is_immediate a
    || match a with
       | Anf.Var id ->
           is_borrowed id || Ident.Set.mem id live
       | MutVar _ | BorrowedField _ -> true
       | _ -> false
  in
  List.compare_lengths flags args = 0 && List.for_all2 valid flags args

(* Fuse a field into borrowed operands while keeping its receiver live.
   A mutable projection has a single consumer and can cross only read-only
   computations, such as the arithmetic and joins used to form an index. *)
let fuse_field_read ~can_borrow ~borrowed_flags ~yielding ~is_owned ~stable id index owner body =
  let open Anf in
  let uses atom = Ident.Set.mem id (atom_vars atom) in
  let live expr = Ident.Set.mem id (Anf.free_vars expr) in
  let rec substitute = function
    | Var v when Ident.same v id -> BorrowedField (index, owner)
    | BorrowedField (i, base) -> BorrowedField (i, substitute base)
    | atom -> atom
  in
  let scalar = function
    | Boxed_scalar a -> Boxed_scalar (substitute a)
    | Raw_scalar _ as v -> v in
  let through_call live flags args rebuild =
    if List.compare_lengths flags args <> 0 then None
    else
      let args = List.map2 (fun borrow arg -> if borrow then substitute arg else arg) flags args in
      if can_borrow live flags args then Some (rebuild args) else None
  in
  let rec allocates_on_continuation = function
    | Let (_, MakeBlock (_, _, _ :: _), _) -> true
    | Let (_, _, body) -> allocates_on_continuation body
    | LetJoin (_, rhs, _) -> allocates_on_continuation rhs
    | If (_, yes, no) ->
        allocates_on_continuation yes || allocates_on_continuation no
    | _ -> false
  in
  let use_in ce =
    let borrowed, consumed = atom_operands ce in
    Ident.Set.mem id borrowed || List.exists uses consumed
  in
  let reader next ce =
    (* The callee can run finalizers or mutate through aliases. Across the
       call, only a projection from a stable, directly owned base can lend
       its owner. A nested receiver may itself come from a mutable field. *)
    let stable_receiver () = stable && match owner with
      | Var base ->
          (* Take a field as an owned argument before a rebuilding call.
             Keeping the otherwise-dead parent live would also keep its
             children shared and prevent reuse down the copied spine. *)
          not (is_owned base && not (Ident.Set.mem base (Anf.free_vars next))
               && allocates_on_continuation next)
      | _ -> false
    in
    match ce with
    | App ((Var fn as callee), args)
      when not (Ident.Set.mem fn yielding) && stable_receiver () ->
        Option.bind (borrowed_flags fn) (fun flags ->
          through_call (Anf.free_vars next) flags args (fun args -> App (callee, args)))
    | DirectApp (({ borrowed_entry = Some (_, flags); yields = false; _ } as target), args)
      when stable_receiver () ->
        through_call (Anf.free_vars next) flags args (fun args -> DirectApp (target, args))
    | ScalarApp (fn, sig_, sargs) ->
        let fused_scalar = List.map (function
          | Scalar_arg (rep, op) -> Scalar_arg (rep, scalar op)
          | Boxed_arg _ as arg -> arg) sargs in
        let candidate = ScalarApp (fn, sig_, fused_scalar) in
        if not (use_in candidate) then Some candidate
        else if not (Ident.Set.mem fn yielding) && stable_receiver () then
          Option.bind (borrowed_flags fn) (fun flags ->
            if List.compare_lengths flags fused_scalar <> 0 then None
            else
              let args_for_borrow = List.map2 (fun borrow -> function
                | Boxed_arg a -> if borrow then substitute a else a
                | Scalar_arg _ -> Unit) flags fused_scalar in
              if can_borrow (Anf.free_vars next) flags args_for_borrow then
                let sargs' = List.map2 (fun borrow -> function
                  | Boxed_arg a -> Boxed_arg (if borrow then substitute a else a)
                  | Scalar_arg _ as s -> s) flags fused_scalar in
                Some (ScalarApp (fn, sig_, sargs'))
              else None)
        else None
    | DirectScalarApp (target, sym, sig_, sargs) ->
        let fused_scalar = List.map (function
          | Scalar_arg (rep, op) -> Scalar_arg (rep, scalar op)
          | Boxed_arg _ as arg -> arg) sargs in
        let candidate = DirectScalarApp (target, sym, sig_, fused_scalar) in
        if not (use_in candidate) then Some candidate
        else if not target.yields && stable_receiver () then
          Option.bind target.borrowed_entry (fun (_, flags) ->
            if List.compare_lengths flags fused_scalar <> 0 then None
            else
              let args_for_borrow = List.map2 (fun borrow -> function
                | Boxed_arg a -> if borrow then substitute a else a
                | Scalar_arg _ -> Unit) flags fused_scalar in
              if can_borrow (Anf.free_vars next) flags args_for_borrow then
                let sargs' = List.map2 (fun borrow -> function
                  | Boxed_arg a -> Boxed_arg (if borrow then substitute a else a)
                  | Scalar_arg _ as s -> s) flags fused_scalar in
                Some (DirectScalarApp (target, sym, sig_, sargs'))
              else None)
        else None
    | FloatBinop (op, a, b) -> Some (FloatBinop (op, scalar a, scalar b))
    | FloatMath (sym, args) -> Some (FloatMath (sym, List.map scalar args))
    | FloatCompare (op, a, b) -> Some (FloatCompare (op, scalar a, scalar b))
    | Field (i, kind, base) -> Some (Field (i, kind, substitute base))
    | FloatField (i, base) -> Some (FloatField (i, substitute base))
    | Unop (((String_length | Array_length | Isint) as op), base) ->
        Some (Unop (op, substitute base))
    | Binop ((Cmp _ as op), a, b) ->
        Some (Binop (op, substitute a, substitute b))
    | ArrayGet (safe, kind, arr, i) ->
        Some (ArrayGet (safe, kind, substitute arr, i))
    | ArraySet (safe, kind, arr, i, v) ->
        Some (ArraySet (safe, kind, substitute arr, substitute i, v))
    | StringGet (safe, str, i) -> Some (StringGet (safe, substitute str, i))
    | BytesGetN (safe, width, str, i) ->
        Some (BytesGetN (safe, width, substitute str, i))
    | BytesSet (safe, str, i, v) ->
        Some (BytesSet (safe, substitute str, substitute i, v))
    | BytesSetN (safe, str, i, word) ->
        Some (BytesSetN (safe, substitute str, substitute i, word))
    | _ -> None
  in
  let consumes_owner ce =
    match owner with
    | Var base ->
        let _, consumed = atom_operands ce in
        List.exists (function Var v -> Ident.same v base | _ -> false) consumed
    | _ -> false
  in
  let can_cross_call next ce =
    match owner with
    | Var base ->
        not (is_owned base && consumes_owner ce)
        && not (is_owned base && not (Ident.Set.mem base (Anf.free_vars next))
                && allocates_on_continuation next)
    | _ -> false
  in
  let can_cross next ce =
    match ce with
    | Atom _ | Field _ | FloatField _
    | Binop ((Add | Sub | Mul | And | Or | Xor | Lsl | Lsr | Asr | Cmp _), _, _)
    | FloatBinop _ | FloatMath _ | FloatSign _ | FloatCompare _ | FloatOfInt _ | IntOfFloat _
    | IntegerOfInt _ | ScalarValue (Integer_scalar _, Raw_scalar _)
    | Unop ((String_length | Array_length | Isint), _)
    | ArrayGet (false, (Int_array | Addr_array), _, _)
    | StringGet (false, _, _) -> true
    | App (Var fn, args) ->
        (match borrowed_flags fn with
         | Some flags when List.compare_lengths flags args = 0 ->
             not (Ident.Set.mem fn yielding) && can_cross_call next ce
         | _ -> false)
    | ScalarApp (fn, _, args) ->
        (match borrowed_flags fn with
         | Some flags when List.compare_lengths flags args = 0 ->
             not (Ident.Set.mem fn yielding) && can_cross_call next ce
         | _ -> false)
    | DirectApp ({ yields = false; _ }, _) | DirectScalarApp ({ yields = false; _ }, _, _, _) ->
        can_cross_call next ce
    | _ -> false
  in
  let can_delay_snapshot = function
    | Atom (Var _ | Int _ | Char _ | Unit)
    | Unop (Isint, _)
    | Field (_, (Immediate_field | Immutable_field), _)
    | IntegerOfInt _ | ScalarValue (Integer_scalar _, Raw_scalar _)
    | Binop ((Add | Sub | Mul | And | Or | Xor | Lsl | Lsr | Asr | Cmp _), _, _) -> true
    | _ -> false
  in
  let rec index_expression = function
    | Halt _ -> true
    | Let (_, ce, next) -> can_delay_snapshot ce && index_expression next
    | If (_, yes, no) | LetJoin (_, yes, no) ->
        index_expression yes && index_expression no
    | _ -> false
  in
  let switch_read scrut arms fail =
    uses scrut
    && not (List.exists (fun (_, arm) -> live arm) arms)
    && not (Option.fold ~none:false ~some:live fail)
  in
  let rec fuse = function
    | Let (result, ce, next) when use_in ce -> (
        match reader next ce with
        | Some ce' when not (use_in ce') ->
            let next =
              if not (live next) then Some next
              else if (if stable then can_cross next ce else can_delay_snapshot ce) then fuse next
              else None
            in
            Option.map (fun next -> Let (result, ce', next)) next
        | _ -> None)
    | Let (result, ce, next) when (if stable then can_cross next ce else can_delay_snapshot ce) ->
        Option.map (fun next -> Let (result, ce, next)) (fuse next)
    | LetJoin (result, rhs, next) when not (live next) ->
        Option.map (fun rhs -> LetJoin (result, rhs, next)) (fuse rhs)
    | LetJoin (result, rhs, next) when not stable && index_expression rhs && not (live rhs) ->
        Option.map (fun next -> LetJoin (result, rhs, next)) (fuse next)
    | If (cond, yes, no) when uses cond && not (live yes || live no) ->
        Some (If (substitute cond, yes, no))
    | If (cond, yes, no) when not stable ->
        (* A constructor test can lead to a payload read on either edge.
           Each path must preserve the field until its last projected use. *)
        let arm expr = if live expr then fuse expr else Some expr in
        (match arm yes, arm no with
         | Some yes, Some no -> Some (If (substitute cond, yes, no))
         | _ -> None)
    | ScalarIf (rep, cond, yes, no) when uses cond && not (live yes || live no) ->
        Some (ScalarIf (rep, substitute cond, yes, no))
    | Switch (scrut, sw)
      when switch_read scrut (sw.consts @ sw.blocks) sw.fail ->
        Some (Switch (substitute scrut, sw))
    | StringSwitch (scrut, arms, fail) when switch_read scrut arms fail ->
        Some (StringSwitch (substitute scrut, arms, fail))
    | _ -> None
  in
  fuse body

type view_owner = Field_owner | Mutable_slot of Ident.t

type view_access = {
  read : bool;
  overwrite : bool;
  loop_read : bool;
}

(* Views never transfer ownership. Field views stay local to the compiler's
   known reads, and snapshots may be borrowed until their slot is overwritten. *)
let analyze_view owner id body =
  let open Anf in
  let exception Unsafe_view in
  let uses atom = Ident.Set.mem id (atom_vars atom) in
  let captures lf = Ident.Set.mem id (free_vars lf.body) in
  let access ?(overwrite = false) read = { read; overwrite; loop_read = false } in
  let no_access = access false in
  let alternate a b =
    { read = a.read || b.read; overwrite = a.overwrite || b.overwrite;
      loop_read = a.loop_read || b.loop_read }
  in
  let sequence a b =
    if a.overwrite && b.read then raise Unsafe_view;
    alternate a b
  in
  let operation ce =
    let borrowed, consumed = atom_operands ce in
    if List.exists uses consumed then raise Unsafe_view;
    let read = Ident.Set.mem id borrowed in
    match owner, ce with
    | _, Fun lf when captures lf -> raise Unsafe_view
    | Field_owner, (App _ | ScalarApp _ | DirectApp _ | DirectScalarApp _ | Ccall _ | NativeCcall _) when read -> raise Unsafe_view
    | Mutable_slot slot, (Assign (target, _) | AssignImm (target, _) | AssignScalar (target, _, _)) ->
        access ~overwrite:(Ident.same target slot) read
    | _ -> access read
  in
  let repeated access =
    if access.read && access.overwrite then raise Unsafe_view;
    { access with loop_read = access.read }
  in
  let rec scan = function
    | Halt a | Raise (_, _, a) -> if uses a then raise Unsafe_view else no_access
    | StaticRaise (_, args) -> if List.exists uses args then raise Unsafe_view else no_access
    | HaltScalar _ | Unwind -> no_access
    | Let (_, ce, body) | MutLet (_, ce, body) ->
        let before = operation ce in
        sequence before (scan body)
    | LetJoin (_, a, b) | TryWith (a, _, b) | StaticCatch (a, _, _, b, _) ->
        sequence (scan a) (scan b)
    | LetRec (defs, body) ->
        if List.exists (fun (rb : rec_binding) -> captures rb.def) defs then raise Unsafe_view;
        scan body
    | If (cond, yes, no) | ScalarIf (_, cond, yes, no) ->
        sequence (access (uses cond)) (alternate (scan yes) (scan no))
    | While (cond, body) -> repeated (sequence (scan cond) (scan body))
    | For (_, lo, hi, _, body) ->
        sequence (access (uses lo || uses hi)) (repeated (scan body))
    | (Switch (scrutinee, _) | StringSwitch (scrutinee, _, _)) as expr ->
        let branches = fold_children (fun acc arm -> alternate acc (scan arm)) no_access expr in
        sequence (access (uses scrutinee)) branches
    | _ -> raise Unsafe_view
  in
  try Some (scan body) with Unsafe_view -> None

let field_is_read_only_in_loop id body =
  Option.exists (fun access -> access.loop_read) (analyze_view Field_owner id body)

let read_only_slot_snapshot slot id body =
  Option.is_some (analyze_view (Mutable_slot slot) id body)

(* Every branch must leave the result owned by the same slot. A lazy option
   can also establish ownership of the result through its immutable payload. *)
let mutable_slot_result snapshots body =
  let open Anf in
  let read_slot snapshots = function
    | MutVar slot -> Some slot
    | Var value -> Ident.Map.find_opt value snapshots
    | _ -> None in
  let keep construct = Option.map (fun (slot, field, body) -> slot, field, construct body) in
  let rec scan snapshots = function
    | Halt value -> Option.map (fun slot -> slot, None, Halt Unit) (read_slot snapshots value)
    | Let (id, (Assign (slot, Var value) as assign), Halt (Var result))
      when Ident.same value result ->
        Some (slot, None, Let (id, assign, Halt Unit))
    | Let (box, (MakeBlock (0, _, [Var value]) as make),
        Let (id, (Assign (slot, Var stored) as assign), Halt (Var result)))
      when Ident.same box stored && Ident.same value result ->
        Some (slot, Some 0, Let (box, make, Let (id, assign, Halt Unit)))
    | Let (id, Field (0, Immutable_field, owner), Halt (Var result))
      when Ident.same id result ->
        Option.map (fun slot -> slot, Some 0, Halt Unit) (read_slot snapshots owner)
    | Let (id, ce, body) ->
        let snapshots =
          match ce with
          | Atom value -> Option.fold ~none:snapshots
              ~some:(fun slot -> Ident.Map.add id slot snapshots) (read_slot snapshots value)
          | Assign (slot, _) | AssignImm (slot, _) | AssignScalar (slot, _, _) ->
              Ident.Map.filter (fun _ owner -> not (Ident.same owner slot)) snapshots
          | _ -> snapshots in
        keep (fun body -> Let (id, ce, body)) (scan snapshots body)
    | LetJoin (id, rhs, body) ->
        keep (fun body -> LetJoin (id, rhs, body)) (scan Ident.Map.empty body)
    | If (cond, yes, no) ->
        (match scan snapshots yes, scan snapshots no with
         | Some (slot, field, yes), Some (other, other_field, no)
           when Ident.same slot other && field = other_field ->
             Some (slot, field, If (cond, yes, no))
         | _ -> None)
    | _ -> None
  in
  scan snapshots body

(* Each live reuse token is shadowed until the protected call returns.
   Already-inserted token cleanups may wrap the same error-side pop. *)
let rec add_reuse_to_pop = function
  | Anf.ShadowPop (nv, nr, body) -> Some (Anf.ShadowPop (nv, nr + 1, body))
  | FreeReuse (tok, body) ->
      Option.map (fun body -> Anf.FreeReuse (tok, body)) (add_reuse_to_pop body)
  | _ -> None

let rec rewrite_reuse ?(in_shadow = false) (tok : Ident.t) (e : Anf.aexpr) :
    Anf.aexpr option =
  match e with
  | Let (res, MakeBlock (tag, scan, (_ :: _ as args)), next) when not in_shadow ->
      Some (Let (res, AllocReuse ({ primary = tok; fallback = None }, tag, scan, args), next))
  | Let (res, (AllocReuse (reuse, tag, scan, args) as ce), next) -> (
      match rewrite_reuse ~in_shadow tok next with
      | Some next -> Some (Let (res, ce, next))
      | None when not in_shadow && Option.is_none reuse.fallback ->
          Some (Let (res, AllocReuse ({ reuse with fallback = Some tok }, tag, scan, args), next))
      | None -> None)
  | Let (x, ((Atom _ | Binop _ | IntSelect _ | Unop _ | Field _ | SetField _
             | FloatField _ | SetFloatField _ | SetBoxedFloatField _ | OffsetRef _
             | StringGet _ | BytesSet _ | BytesGetN _ | BytesSetN _ | Bswap16 _ | BswapBint _ | ArrayGet _ | ArraySet _
             | CreateBytes _ | MakeArrayInit _ | MakeArray _ | App _ | DirectApp _
             | ScalarApp _ | DirectScalarApp _
             | IntegerOfInt _ | IntOfInteger _ | IntegerConvert _
             | FloatArrayGet _ | FloatArraySet _ | FloatSign _ | FloatCompare _
             | FloatOfInt _ | IntOfFloat _ | BoxScalar _
             | ScalarLoad _ | ScalarStore _ | ScalarValue _ | FloatBinop _ | FloatMath _ | IntegerBinop _ | IntegerCompare _ | IntegerNeg _ | IntegerShift _
             | Builtin _ | BigarrayAccess _ | Ccall _ | NativeCcall _ | GetGlobal _ | Assign _ | AssignImm _
             | ReadScalarSlot _ | AssignScalar _
             | MakeBlock (_, _, [])) as ce), body) ->
      Option.map (fun body -> Anf.Let (x, ce, body)) (rewrite_reuse ~in_shadow tok body)
  | CheckExn (exception_kind, on_err, on_ok) ->
      let on_err = if in_shadow then add_reuse_to_pop on_err else Some on_err in
      Option.bind on_err (fun on_err ->
          Option.map
            (fun on_ok -> Anf.CheckExn (exception_kind, FreeReuse (tok, on_err), on_ok))
            (rewrite_reuse ~in_shadow tok on_ok))
  | LetJoin (id, rhs, body) when not in_shadow ->
      Option.map (fun rhs -> Anf.LetJoin (id, rhs, body)) (rewrite_reuse tok rhs)
  | DropReuse (v, prior, body) ->
      Option.map (fun body -> Anf.DropReuse (v, prior, body)) (rewrite_reuse ~in_shadow tok body)
  | FreeReuse (prior, body) ->
      Option.map (fun body -> Anf.FreeReuse (prior, body)) (rewrite_reuse ~in_shadow tok body)
  | Retain (x, body) ->
      Option.map (fun body -> Anf.Retain (x, body)) (rewrite_reuse ~in_shadow tok body)
  | Release (x, body) ->
      Option.map (fun body -> Anf.Release (x, body)) (rewrite_reuse ~in_shadow tok body)
  | ReleaseMut (x, body) ->
      Option.map (fun body -> Anf.ReleaseMut (x, body)) (rewrite_reuse ~in_shadow tok body)
  | ShadowPush (vs, ms, rtoks, body) when not in_shadow ->
      Option.map (fun body -> Anf.ShadowPush (vs, ms, tok :: rtoks, body))
        (rewrite_reuse ~in_shadow:true tok body)
  | ShadowPop (nv, nr, body) ->
      let nr = if in_shadow then nr + 1 else nr in
      Option.map (fun body -> Anf.ShadowPop (nv, nr, body))
        (rewrite_reuse ~in_shadow:false tok body)
  | If (c, th, el) when not in_shadow -> (
      match
        (rewrite_reuse ~in_shadow tok th, rewrite_reuse ~in_shadow tok el)
      with
      | Some th', Some el' -> Some (If (c, th', el'))
      | Some th', None -> Some (If (c, th', FreeReuse (tok, el)))
      | None, Some el' -> Some (If (c, FreeReuse (tok, th), el'))
      | None, None -> None)
  | _ -> None

let inject_reuse token body = rewrite_reuse token body
