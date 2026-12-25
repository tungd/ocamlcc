(** A solver session for one workspace and toolchain. *)
type t
type outcome = Proved | Counterexample of (string * string) list | Inconsistent | Unknown of string

val default_timeout_ms : int
val executable : unit -> string option
(** An explicit [OCC_Z3] overrides discovery on PATH and beside the tool. *)

val create : root:string -> timeout_ms:int -> export:string option -> (t, string) result
val for_compiler : cache:string option -> (t, string) result
(** Direct compiler builds respect [--no-cache] and write no workspace manifest. *)

val solve : ?feasibility:bool -> t -> name:string -> inputs:(string * string) list -> smt:string ->
  (outcome * bool, string) result
(** [smt] contains declarations and the negated verification condition, without
    a check-sat command. [inputs] maps source names to scalar SMT variables.
    With [feasibility:true], a model proves the preconditions satisfiable
    and an unsatisfiable query yields [Inconsistent]. Only successful
    results are cached. The return flag indicates a cache hit. *)
