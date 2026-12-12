(** JSON rendering shared by machine-readable CLI reports.
    Object values and list elements must already be encoded. *)
val string : string -> string
val int : int -> string
val object_ : (string * string) list -> string
val list : ('a -> string) -> 'a list -> string
val location : Location.t -> string
