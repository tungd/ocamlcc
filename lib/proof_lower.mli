(** Pure scalar contract signature checks and SMT obligation lowering. *)

val check_signature : Contracts.t -> Types.signature -> unit
(** Raise [Proof_ir.Unsupported] if [spec] does not match the resolved public type. *)

val lower : int -> Contracts.t -> Typedtree.implementation -> Proof_ir.obligation list
(** Lower [spec] against [impl] for integer width [bits]. *)
