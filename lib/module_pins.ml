open Anf

module Root = struct
  type t = Slot of Ident.t | Unit_block of string

  let compare a b =
    match a, b with
    | Slot a, Slot b -> Ident.compare a b
    | Unit_block a, Unit_block b -> String.compare a b
    | Slot _, Unit_block _ -> -1
    | Unit_block _, Slot _ -> 1
end

module Path = struct
  (* Field indices from the root outward. *)
  type t = Root.t * int list

  let compare (a, xs) (b, ys) =
    match Root.compare a b with 0 -> List.compare Int.compare xs ys | order -> order

  (* [ocamlcc_pin_path] reads 16 bits a level, with zero as the end. *)
  let max_depth = 3
  let encode indices = List.fold_right (fun index rest -> (rest lsl 16) lor (index + 1)) indices 0

  let extend (root, indices) index =
    if List.length indices < max_depth && index < 0xFFFF then Some (root, indices @ [index])
    else None
end

module Paths = Set.Make (Path)

(* Every immutable path the unit reads. Binders precede their uses. *)
let read_paths code =
  let known = Ident.Tbl.create 64 in
  let paths = ref Paths.empty in
  let resolve = function
    | ModuleSlot (id, _) -> Some (Root.Slot id, [])
    | Var id -> Ident.Tbl.find_opt known id
    | _ -> None
  in
  let rec visit expr =
    (match expr with
     | Let (id, Fun lf, _) -> ignore id; visit lf.body
     | Let (id, ce, _) ->
         let path = match ce with
           | GetGlobal name -> Some (Root.Unit_block name, [])
           | Atom atom -> resolve atom
           | Field (index, Immutable_field, owner) ->
               let path = Option.bind (resolve owner) (fun path -> Path.extend path index) in
               Option.iter (fun path -> paths := Paths.add path !paths) path;
               path
           | _ -> None
         in
         Option.iter (Ident.Tbl.replace known id) path
     | LetRec (bindings, _) -> List.iter (fun { def; _ } -> visit def.body) bindings
     | _ -> ());
    iter_children visit expr
  in
  visit code;
  !paths

let pin value indices next =
  Let (Ident.create_local "pin",
       Ccall ("ocamlcc_pin_path", [value; Int (Path.encode indices)]), next)

let run program =
  let slots, units =
    Paths.fold (fun (root, indices) (slots, units) ->
      match root with
      | Slot id ->
          Ident.Map.update id (fun paths -> Some (indices :: Option.value ~default:[] paths)) slots,
          units
      | Unit_block name -> slots, (name, indices) :: units)
      (read_paths program.code) (Ident.Map.empty, [])
  in
  let is_immediate id = Ident.Map.find_opt id program.value_kinds = Some Lambda.Pintval in
  (* Slots are stored on the initializer's straight path. Pin before the
     store, while a new value still has one reference. *)
  let rec publish = function
    | Let (unit, (StoreModuleSlot (id, value) as store), next) when not (is_immediate id) ->
        let paths = match Ident.Map.find_opt id slots with
          | None | Some [] -> [[]]
          | Some paths -> paths
        in
        List.fold_right (pin value) paths (Let (unit, store, publish next))
    | Let (id, ce, next) -> Let (id, ce, publish next)
    | MutLet (id, ce, next) -> MutLet (id, ce, publish next)
    | LetJoin (id, first, next) -> LetJoin (id, first, publish next)
    | LetRec (bindings, next) -> LetRec (bindings, publish next)
    | other -> other
  in
  (* The unit that owns a block pins its fields. Only deeper paths are left. *)
  let pin_imported (name, indices) next =
    match indices with
    | [] | [_] -> next
    | _ ->
        let block = Ident.create_local "imported" in
        Let (block, GetGlobal name, pin (Var block) indices next)
  in
  { program with code = List.fold_right pin_imported units (publish program.code) }
