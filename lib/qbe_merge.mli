(** Merge identical and compatible branch tails before phi fan-in is bounded. *)
val run :
  fresh_label:(string -> string) ->
  fresh_temp:(string -> Qbe_types.t) ->
  Qbe_types.block list -> Qbe_types.block list
