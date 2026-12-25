(** Symbolic execution of pure expressions. Every check carries the path on
    which the source operation is evaluated. *)
type t
type value
type obligation = {
  kind : string;
  loc : Location.t;
  inputs : (string * string) list;
  smt : string;
  feasibility : bool;
}
exception Unsupported of Location.t * string

val create : bits:int -> Contracts.t -> t
val arguments : t -> value list
val path : t -> value
val branch : t -> value -> value -> bool -> value
val merge : t -> Location.t -> value -> value -> value -> value
val optional : value option -> value
val option_parts : Location.t -> value -> value * value option
val bool : bool -> value
val unit_val : value
val integer : t -> Location.t -> int -> value
val primitive : t -> Location.t -> value -> string -> value list -> value
val finish : t -> value -> obligation list

(** Local induction variables are independent of the initial call. *)
val arbitrary_int : t -> string -> value
val forget_writes : t -> unit
(** Give every array the function may write unconstrained contents. *)

val prove : t -> Location.t -> string -> value -> value -> unit
val restrict : t -> value -> bool -> unit
