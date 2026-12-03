type output = { source : string; header : string }

val exported_symbol : string -> string -> string

val emit :
  ?cmis:(string * string) list ->
  modname:string -> exported:(int list * Ident.t) list -> Anf.program ->
  (output, string) result
(** Lower the supported single-unit subset of post-ARC ANF to C. The C ABI
    uses tagged values and consuming parameters. *)
