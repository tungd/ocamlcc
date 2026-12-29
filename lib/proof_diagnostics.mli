(** Policy for declared interface contracts. Independent of runtime wrappers. *)
module Mode : sig
  type t = Off | Warn | Error
  val parse : string -> (t, string) result
end

type t
val may_have_requirements : string -> bool
(** Fast negative filter on raw interface or pack source before loading a dependency. *)
val check_interface : Mode.t -> string -> (unit, string) result
(** Check contract syntax when compiling an interface by itself. *)

val create :
  ?imports:(Proof_check.t -> (unit, string) result) ->
  mode:Mode.t -> bits:int -> solver:(unit -> (Proof_solver.t, string) result) -> unit -> t

val run :
  t option -> source_path:(string -> string) ->
  interfaces:(string * string) list ->
  (Proof_check.t option -> ('a, string) result) -> ('a, string) result
(** Each interface pairs its effective unit name with the original source path.
    Call the visitor with [None] when verification is disabled or neither
    root contracts nor imported requirements apply. Report findings through
    the compiler diagnostic printer. *)

val verify_units :
  t option -> source_path:(string -> string) ->
  implementation:(string -> (Parsetree.structure option, string) result) ->
  request:(Dep_graph.Step.t -> Pipeline.Request.t) ->
  Dep_graph.Step.t list -> (unit, string) result
(** Check the original bodies against the staged CMIs, including cache hits.
    Does not run rewriters, emit artifacts or inspect runtime wrappers. *)
