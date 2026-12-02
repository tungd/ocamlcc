external compile_raw : string -> string -> string -> (unit, string) result
  = "ocamlcc_qbe_compile_ml"

let compile ~target ~ssa_path ~asm_path =
  compile_raw target ssa_path asm_path
