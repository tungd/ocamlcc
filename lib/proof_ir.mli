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
  callee : string option;
}
type step =
  | Check of obligation
  | Use of { symbol : string; spec : Contracts.t; loc : Location.t }
(** Only use the SMT context following [Use] after discharging the named
    callee's value obligations at the same integer width. *)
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
val preconditions : t -> Location.t -> string -> Contracts.t -> value list -> unit
(** Check requirements without using a return value or making a frame assumption. *)
val call : t -> Location.t -> value -> string -> Contracts.t -> value list -> value
(** Check actual arguments under the call guard and introduce a fresh result
    constrained by the callee's normal-return guarantees. *)
val steps : t -> step list
(** The ordered prefix already checked, without a postcondition on the caller. *)
val finish : t -> value -> step list

(** Local induction variables are independent of the initial call. *)
val arbitrary_int : t -> string -> value
val forget_writes : t -> unit
(** Give every array the function may write unconstrained contents. *)

val prove : t -> Location.t -> string -> value -> value -> unit
val restrict : t -> value -> bool -> unit
