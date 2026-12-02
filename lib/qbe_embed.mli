val compile : target:string -> ssa_path:string -> asm_path:string -> (unit, string) result
(** Compile QBE SSA at [ssa_path] for [target] into assembly at [asm_path]
    using the in-process vendored QBE library. *)
