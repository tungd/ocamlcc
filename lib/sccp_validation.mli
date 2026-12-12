(** Check a proposed integer fold after SCCP has substituted known operands.
    Operands must be in the target's signed range. *)
val check : int_bits:int -> before:Anf_ir.cexpr -> result:int -> (unit, string) result
