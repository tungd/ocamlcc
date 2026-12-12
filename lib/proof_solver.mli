(** A solver session for one workspace and toolchain. *)
type t
type outcome = Proved | Counterexample of (string * string) list | Unknown of string

val create : root:string -> timeout_ms:int -> export:string option -> (t, string) result
val solve : t -> name:string -> inputs:(string * string) list -> smt:string ->
  (outcome * bool, string) result
(** [smt] contains declarations and the negated verification condition, without
    a check-sat command. [inputs] maps source names to scalar SMT variables.
    The flag indicates a reusable proof in this workspace. *)
