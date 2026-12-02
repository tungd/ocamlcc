type output = { source : string; header : string }

val emit :
  modname:string -> exported:(int list * Ident.t) list -> Anf.program ->
  (output, string) result
(** Lower the supported single-unit subset of post-ARC ANF to C. The C ABI
    uses tagged values and consuming parameters. *)
