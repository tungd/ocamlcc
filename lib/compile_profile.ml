external snapshot : string -> string -> unit = "ocamlcc_compile_profile" [@@noalloc]

let enabled = Sys.getenv_opt "OCC_MEMORY_PROFILE" = Some "1"

let mark unit_name stage = if enabled then snapshot unit_name stage
