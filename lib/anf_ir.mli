include module type of struct include Anf_types end

val native_scalar : Primitive.native_repr -> scalar_rep option

(* Visit immediate control-flow children in source order. Function bodies
   are separate regions and are entered explicitly by their callers. *)
val map_arms : (aexpr -> aexpr) -> ('key * aexpr) list -> ('key * aexpr) list
val map_switch_cases : (aexpr -> aexpr) -> switch_cases -> switch_cases

(* Evaluate for effect only. A result of any type dies where it is produced. *)
val discard_result : aexpr -> aexpr
val constant_of_atom : atom -> const_item option

val fold_children : ?stop:('a -> bool) -> ('a -> aexpr -> 'a) -> 'a -> aexpr -> 'a
val exists_child : (aexpr -> bool) -> aexpr -> bool
val iter_children : (aexpr -> unit) -> aexpr -> unit

(* Named functions, including nested definitions, in reverse preorder. *)
val function_bindings : aexpr -> (Ident.t * lfunction) list

val scalar_rep : Lambda.bigarray_kind -> scalar_rep option
val scalar_operand_vars : Ident.Set.t -> scalar_operand -> Ident.Set.t
val byte_store_vars : ?include_raw:bool -> Ident.Set.t -> Byte_store.t -> Ident.Set.t
val returns_scalar : aexpr -> bool
val free_vars : aexpr -> Ident.Set.t
val function_free_vars : lfunction -> Ident.Set.t
val parameter_free_vars : lfunction -> Ident.Set.t
val reachable_functions : Ident.Set.t -> (Ident.t * lfunction) list -> Ident.Set.t
val bound_parameters : lfunction -> Ident.t list
val integer_literal : Lambda.boxed_integer -> scalar_operand -> int64 option
val is_bounded_local : ?backedge:(Ident.t * int) -> aexpr -> bool

val pure_defs : aexpr -> (Ident.t * lfunction) list

val scalar_layout : Lambda.bigarray_layout -> bool
module Variables : sig
  val atom : Ident.Set.t -> atom -> Ident.Set.t
  val computation :
    ?include_raw:bool ->
    (aexpr -> Ident.Set.t) ->
    Ident.Set.t ->
    cexpr ->
    Ident.Set.t
end
