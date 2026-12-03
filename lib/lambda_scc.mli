val dependencies : Lambda.rec_binding list -> Ident.Set.t Ident.Map.t

(** Return recursive groups in dependency order, preserving member order. *)
val components :
  Lambda.rec_binding list -> Ident.Set.t Ident.Map.t -> Lambda.rec_binding list list
