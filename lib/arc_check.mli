(** Independent ownership check of the ANF produced by [Arc_pass].

    It walks every path of every function and tracks the references that
    frame holds. A value may be read only while a reference keeps it alive.
    A path must consume each owned value, mutable slot and reuse token exactly
    once before it returns, unwinds or jumps back. Paths that meet must agree.
    A call that can suspend must have every held reference on the shadow stack.

    The checker trusts the operand and effect tables in [Arc_analysis],
    codegen's implicit retains, the runtime, and typed immediates. It does not
    model concurrent mutation or prove that a projected field is immutable. *)

module Violation : sig
  type t = {
    context : string;  (** The enclosing function. *)
    message : string;
  }

  val to_string : t -> string
end

val check : borrowed_params:bool list Ident.Map.t -> Anf.program -> Violation.t list
(** At most one violation for each function, in definition order. *)
