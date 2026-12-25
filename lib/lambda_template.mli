(** Bodies of higher-order functions that another unit can specialize. *)

val node_limit : int

val create :
  unit_id:Ident.t ->
  exported:(int list * Ident.t) list ->
  definitions:Lambda.lfunction Ident.Map.t ->
  Ident.t ->
  Lambda.lfunction option
(** A closed copy of a function that calls one of its parameters. Private
    functions it uses are included, and exported ones are read from
    [unit_id]. [None] if it uses any other value of its unit, or has no
    compact encoding. *)

val encode : Lambda.lfunction -> string option
val decode : arity:int -> string -> Lambda.lfunction option
(** A bounded text form without identifiers or source locations. *)
