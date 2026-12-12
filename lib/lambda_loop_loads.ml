open Lambda

module Layout = struct
  type t = Record of int | Int_array of int | Constant_block of int

  let of_value layouts = function
    | Lprim (Pmakeblock (_, Immutable, _), fields, _) -> Some (Record (List.length fields))
    | Lprim (Pmakearray (Pintarray, Immutable), items, _) -> Some (Int_array (List.length items))
    | Lconst (Const_block (_, fields)) -> Some (Constant_block (List.length fields))
    | Lvar owner -> Ident.Map.find_opt owner layouts
    | _ -> None

  let contains layouts owner index size =
    index >= 0
    && Option.fold ~none:false ~some:(fun len -> index < len)
         (Option.bind (Ident.Map.find_opt owner layouts) size)
end

let hoist layouts loop =
  let bindings = ref [] in
  let move kind load =
    let id = Ident.create_local "invariant_load" in
    bindings := (id, kind, load) :: !bindings;
    Lvar id
  in
  let field = function Layout.Record n | Constant_block n -> Some n | Int_array _ -> None in
  let item = function Layout.Int_array n | Constant_block n -> Some n | Record _ -> None in
  let rec load = function
    | (Lprim (Pfield (index, repr, _), [Lvar owner], _) as read)
      when Layout.contains layouts owner index field ->
        move (match repr with Immediate -> Pintval | Pointer -> Pgenval) read
    | Lprim ((Parrayrefs Pintarray | Parrayrefu Pintarray),
             [Lvar owner; (Lconst (Const_int index) as subscript)], loc)
      when Layout.contains layouts owner index item ->
        move Pintval (Lprim (Parrayrefu Pintarray, [Lvar owner; subscript], loc))
    | (Lfunction _ | Lletrec _ | Lfor _ | Lwhile _) as nested -> nested
    | expr -> shallow_map load expr
  in
  let loop = loop load in
  List.fold_left (fun body (id, kind, expr) ->
    Llet (Alias, kind, id, expr, body)) loop !bindings

(* Group short integer scans before ANF inserts the backedge poll. Each
   step still tests the full guard before advancing, including on a short
   final group or a failing checked read. Never duplicate calls or exits. *)
let scan condition body =
  let eligible index =
    let budget = ref 20 and reads = ref 0 in
    let rec pure expr =
      decr budget;
      !budget >= 0 &&
      match expr with
      | Lvar _ | Lmutvar _ | Lconst (Const_int _) -> true
      | Lprim (Parrayrefs Pintarray, [Lvar _; Lmutvar slot], _) ->
          incr reads; Ident.same index slot
      | Lprim ((Pintcomp _ | Psequand | Psequor | Psubint | Paddint), args, _) ->
          List.for_all pure args
      | Llet (_, _, _, rhs, next) -> pure rhs && pure next
      | _ -> false
    in
    pure condition && !reads = 1
  in
  match body with
  | Lassign (index, Lprim (Poffsetint (1 | -1), [Lmutvar slot], loc))
  | Lassign (index, Lprim ((Paddint | Psubint), [Lmutvar slot; Lconst (Const_int 1)], loc))
    when Ident.same index slot && eligible index ->
      let rec group = function
        | 1 -> condition
        | n ->
            let copy = subst (fun _ _ env -> env) ~freshen_bound_variables:true
                Ident.Map.empty condition in
            Lprim (Psequand, [copy; Lsequence (body, group (n - 1))], loc)
      in
      Lwhile (group 8, body)
  | _ -> Lwhile (condition, body)

let run code =
  let rec visit layouts = function
    | Llet (mode, kind, id, expr, body) ->
        let expr = visit layouts expr in
        let inside = match Layout.of_value layouts expr with
          | Some layout -> Ident.Map.add id layout layouts
          | None -> layouts in
        Llet (mode, kind, id, expr, visit inside body)
    | Lwhile (condition, body) ->
        let condition = visit layouts condition in
        let body = visit layouts body in
        hoist layouts (fun load -> scan (load condition) (load body))
    | Lfor (id, start, finish, direction, body) ->
        let body = visit layouts body in
        let visit = visit layouts in
        hoist layouts (fun load -> Lfor (id, visit start, visit finish, direction, load body))
    | expr -> shallow_map (visit layouts) expr
  in
  visit Ident.Map.empty code
