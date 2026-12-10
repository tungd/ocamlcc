type spec = { prog : string; args : string list }

val parse_command : string -> (spec, string) result
(** Split a command into arguments with single quotes, double quotes and
    backslash escapes. The command is executed directly. *)

val prepare_implementation :
  specs:spec list -> dump_source:bool -> string -> (Parsetree.structure option, string) result

val prepare_interface :
  specs:spec list -> dump_source:bool -> string -> (Parsetree.signature option, string) result

module Prepared : sig
  type t
  val empty : t
  val with_load : ?source_path:(string -> string) -> specs:spec list -> dump_source:bool ->
    string list -> (t -> ('a, string) result) -> ('a, string) result
  (** Prepare trees one at a time and scope the temporary artifacts to the callback. *)
  val load_cached :
    ?source_path:(string -> string) -> store:string -> hasher:Build_cache.hasher ->
    driver_digest:Sha256.t -> spec -> string list -> (t, string) result
  (** Prepare sources using a managed driver, reusing verified rewritten ASTs
      for the same source location, bytes, driver and arguments. *)
  val implementation : t -> string -> (Parsetree.structure option, string) result
  val interface : t -> string -> (Parsetree.signature option, string) result
  val cache_fields : t -> string -> (string * string) list
end
