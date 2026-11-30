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

module Prepared : sig
  type t
  val empty : t
  val load : ?source_path:(string -> string) -> specs:spec list -> dump_source:bool -> string list -> (t, string) result
  val load_cached :
    ?source_path:(string -> string) -> store:string -> hasher:Build_cache.hasher ->
    driver_digest:Sha256.t -> spec -> string list -> (t, string) result
  (** Prepare sources using a managed driver, reusing verified rewritten ASTs
      for the same source location, bytes, driver and arguments. *)
  val implementation : t -> string -> Parsetree.structure option
  val interface : t -> string -> Parsetree.signature option
  val cache_fields : t -> string -> (string * string) list
end
