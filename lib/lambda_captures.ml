open Lambda

module Field = struct
  type t = Ident.t * int * immediate_or_pointer
  let compare = Stdlib.compare
end

module Fields = Map.Make (Field)

let extract_fields layouts =
  let bindings = ref Fields.empty in
  let emitted = ref [] in
  let field owner index repr loc =
    let key = owner, index, repr in
    match Fields.find_opt key !bindings with
    | Some id -> Lvar id
    | None ->
        let id = Ident.create_local "capture_field" in
        let kind = match repr with Immediate -> Pintval | Pointer -> Pgenval in
        let projection = Lprim (Pfield (index, repr, Immutable), [Lvar owner], loc) in
        bindings := Fields.add key id !bindings;
        emitted := (id, kind, projection) :: !emitted;
        Lvar id
  in
  let rec rewrite = function
    | Lprim (Pfield (index, repr, _), [Lvar owner], loc)
      when Option.fold ~none:false ~some:(fun size -> index >= 0 && index < size)
        (Ident.Map.find_opt owner layouts) ->
        field owner index repr loc
    | expr -> shallow_map rewrite expr
  in
  let bind body = List.fold_left (fun body (id, kind, projection) ->
    Llet (Alias, kind, id, projection, body)) body !emitted in
  rewrite, bind

let project code =
  let rec visit layouts = function
    | Llet (mode, kind, id, Lfunction def, body) ->
        let rewrite, bind = extract_fields layouts in
        let def = map_lfunction (fun code -> visit layouts (rewrite code)) def in
        bind (Llet (mode, kind, id, Lfunction def, visit layouts body))
    | Llet (mode, kind, id, rhs, body) ->
        let rhs = visit layouts rhs in
        let layout = match rhs with
          | Lprim (Pmakeblock (_, Immutable, _), fields, _) -> Some (List.length fields)
          | Lvar alias -> Ident.Map.find_opt alias layouts
          | _ -> None
        in
        let inside = Option.fold ~none:layouts ~some:(fun size -> Ident.Map.add id size layouts) layout in
        Llet (mode, kind, id, rhs, visit inside body)
    | Lletrec (defs, body) ->
        let rewrite, bind = extract_fields layouts in
        let defs = List.map (fun rb ->
          { rb with def = map_lfunction (fun code -> visit layouts (rewrite code)) rb.def }) defs in
        bind (Lletrec (defs, visit layouts body))
    | Lfunction def ->
        let rewrite, bind = extract_fields layouts in
        let def = map_lfunction (fun code -> visit layouts (rewrite code)) def in
        bind (Lfunction def)
    | expr -> shallow_map (visit layouts) expr
  in
  visit Ident.Map.empty code
