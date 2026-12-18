val run :
  ?exported:Ident.t list ->
  ?enable_scalar_workers:bool ->
  Anf_ir.program ->
  Anf_ir.program
(** Select and carry unboxed scalar temporaries inside ANF. *)
