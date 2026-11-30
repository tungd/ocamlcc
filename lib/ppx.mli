type spec = { prog : string; args : string list }

val parse_command : string -> (spec, string) result
(** Split a command into arguments with single quotes, double quotes and
    backslash escapes. The command is executed directly. *)

val rewrite_implementation :
  specs:spec list -> filename:string -> Parsetree.structure ->
  (Parsetree.structure, string) result

val rewrite_interface :
  specs:spec list -> filename:string -> Parsetree.signature ->
  (Parsetree.signature, string) result

val parse_and_rewrite_impl :
  specs:spec list -> filename:string -> (Parsetree.structure, string) result

val parse_and_rewrite_intf :
  specs:spec list -> filename:string -> (Parsetree.signature, string) result
