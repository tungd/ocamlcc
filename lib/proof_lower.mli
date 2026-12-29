(** Pure scalar contract signature checks and SMT obligation lowering. *)

val check_signature : Contracts.t -> Types.signature -> unit
(** Raise [Proof_ir.Unsupported] if [spec] does not match the resolved public type. *)

val resolver :
  modname:string -> lookup:(string -> (string * Contracts.t) option) ->
  Typedtree.implementation -> Path.t -> (string * Contracts.t) option
(** Resolve typed calls to public bindings without matching local names. *)

val lower : ?resolve:(Path.t -> (string * Contracts.t) option) ->
  int -> Contracts.t -> Typedtree.implementation -> Proof_ir.step list
(** Lower [spec] against [impl] for integer width [bits]. *)

type body = (Proof_ir.step list, Location.t * string) result
val checked : resolve:(Path.t -> (string * Contracts.t) option) ->
  int -> Contracts.t -> Typedtree.implementation -> body
(** Check the public signature and lower the body while its typing
    environment is available. Solver work is deferred until use. *)

type caller = { spec : Contracts.t; checks : body; approximation : string option }
(** A failed check under [approximation] is inconclusive. The enclosing code
    can restrict the arguments further than the available local facts. *)

val call_sites :
  resolve:(Path.t -> (string * Contracts.t) option) ->
  skip:(public:bool -> string -> bool) -> bits:int -> Typedtree.implementation ->
  caller list
(** Direct applications of preconditions in callers without value clauses. *)
