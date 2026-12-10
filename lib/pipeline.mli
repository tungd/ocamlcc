val module_name_of_file : string -> string

include module type of struct include Pipeline_types end

val compile_source : ?ast:Parsetree.structure -> Request.t -> string -> (Output.t, string) result
(** Compile an in-memory OCaml implementation. The output includes its emitted
    or selected CMI, when present, and the requested cross-unit facts. *)

val compile_file : ?ast:Parsetree.structure -> ?input:string -> Request.t -> (Output.t, string) result
(** Read and compile an implementation. [input] overrides the disk path while
    the request filename remains its source location. *)

val compile_file_to : ?ast:Parsetree.structure -> ?input:string -> ?before_emit:(Anf.exports -> unit) ->
  output:Destination.t -> Request.t ->
  (unit Output.artifact, string) result
(** Compile an implementation, call [before_emit] with its final exports,
    and stream its SSA to the destination. *)

val compile_embedded_file :
  ?ast:Parsetree.structure -> Request.t -> (Embedded_c.output, string) result
(** Emit C for the single-unit embedded subset with the core front end and ARC pass. *)

val compile_interface_file : ?ast:Parsetree.signature -> ?input:string -> Request.t -> (string, string) result
(** Compile an interface with the same source location rules and return its CMI. *)

val compile_prepared :
  parsed:Ppx.Prepared.t -> kind:[ `Mli | `Ml ] -> ?input:string -> Request.t ->
  (Output.t option, string) result
(** Use the prepared tree for the input path. An interface step writes its CMI
    and has no assembly to return. *)

val compile_prepared_to :
  parsed:Ppx.Prepared.t -> kind:[ `Mli | `Ml ] -> ?input:string -> output:Destination.t -> Request.t ->
  (unit Output.artifact option, string) result
(** Like [compile_prepared], with streamed SSA for implementation steps. *)

val copy_interface : prefix:string -> 'ssa Output.artifact -> unit
