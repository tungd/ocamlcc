include module type of struct include Anf_ir end

val integer_literal : Lambda.boxed_integer -> scalar_operand -> int64 option

val lower :
  ?use_builtins:bool ->
  ?include_dirs:string list ->
  ?stdlib_dir:string ->
  ?imports:(string * exports) list ->
  ?load_exports:(string -> exports option) ->
  ?nonsuspending_externals:string list ->
  ?optimize:bool ->
  ?int_bits:int ->
  ?debug_info:bool ->
  ?source_file:string ->
  collect_exports:bool ->
  Lambda.program ->
  (program * (int list * Ident.t) list, string) result

val of_lambda :
  ?use_builtins:bool ->
  ?include_dirs:string list ->
  ?stdlib_dir:string ->
  Lambda.program ->
  (program, string) result
