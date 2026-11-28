val closure : Codegen_ctx.t -> tail:bool -> Qbe_il.t -> Qbe_il.t list -> Qbe_il.t
(** Apply an owned closure to owned boxed arguments. A tail application may
    close the current block when its arguments fit the target ABI. *)
