(** One verification session over resolved interfaces and typed bodies. *)
type t
val create : ?symbol:string -> ?values_only:bool -> bits:int -> unit -> t
(** Use [values_only] for a second integer width in the same review. *)
val capabilities : t -> Capability_analysis.t
(** The target-independent analysis can also supply the semantic index. *)
val declare : t -> modname:string -> Contracts.t list -> unit
val has_work : t -> bool
val checks_callers : t -> bool
val needs_body : t -> modname:string -> bool
val needs_imports : t -> bool
val implementation : ?streaming:bool -> t -> modname:string -> Typedtree.implementation -> unit
(** With [streaming], collect helper calls even before the caller's
    interface has been visited. Otherwise declare all interfaces first. *)
val import_capability :
  t -> canonical:string -> display:string -> Capability_analysis.summary -> unit
val import_resource :
  t -> canonical:string -> cmi:string -> proof:Resource_analysis.result ->
  Resource_analysis.signature -> unit
type imported =
  | External of string
  | Bodies of { native : Proof_lower.body; embedded : Proof_lower.body }

val import_value :
  t -> symbol:string -> aliases:string list -> cmi:string -> Contracts.t ->
  imported -> unit
(** Register a dependency's checked interface and lowered body. Registration
    alone never makes a postcondition available. *)

module Finding : sig
  type t = {
    symbol : string;
    spec : Contracts.t;
    loc : Location.t;
    kind : string;
    status : string;
    cached : bool;
    inputs : (string * string) list;
    via : string list;
    forbidden : string list;
    unknowns : string list;
    assumptions : string list;
    reason : string;
  }
  val resolved : t -> bool
  val detail : t -> string
end

val verify :
  ?cache:(Summary_cache.t * string) ->
  ?capabilities:Capability_analysis.results ->
  solver:(unit -> (Proof_solver.t, string) result) ->
  t -> Finding.t list
(** Collect every verdict, including solver failures as unresolved findings.
    A solver is only opened for reachable SMT obligations. *)
