(** Per-workspace snapshot. Only printable facts survive the typing of a unit. *)
type t
val create : unit -> t
val implementation : t -> modname:string -> Typedtree.structure -> Types.signature -> unit
(** Supply [impl.signature] from [Typemod.type_implementation] so a companion
    interface constrains the public surface. *)
val interface : t -> modname:string -> Typedtree.signature -> unit

type declaration = {
  symbol : string;
  kind : string;
  signature : string;
  location : Location.t;
  doc : string option;
}

val declarations : t -> declaration list
val query : t -> ?compact:bool -> json:bool -> string -> string -> (string, string) result

type reference = { symbol : string; caller : string; location : Location.t }
val references : t -> string -> reference list

val prepare_holes : Parsetree.structure -> Parsetree.structure
(** Use only in [holes] requests. Other requests and code generation must
    reject an unresolved [[%hole]] extension normally. *)

val record_test : t -> file:string -> name:string -> unit

type impact = { callers : string list; tests : string list }
val impact : t -> string -> impact
(** Traverse reverse references from a qualified symbol, unit or filename. *)

type effects = { raises : bool option; suspends : bool option }
(** [Some true] means a conservative "may". [None] signals unavailable facts. *)
val record_effects : t -> symbol:string -> raises:bool option -> suspends:bool option -> unit
val effects : t -> string -> effects option
val record_capabilities : t -> symbol:string -> Capability_analysis.summary -> unit
val capabilities : t -> string -> Capability_analysis.summary option
val record_contract : t -> symbol:string -> string -> unit
val contract : t -> string -> string option
