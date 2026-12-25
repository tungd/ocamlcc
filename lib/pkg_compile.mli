include module type of struct include Pkg_build_types.Compile end

val compile :
  tools:Pkg_toolchain.t -> scope:scope -> wrapping:Ocpkg_format.wrapping ->
  exports:string list -> ?cache:string -> ?cflags:string list ->
  ?rewriter:Rewriter.t -> ?source_path:(string -> string) ->
  ?verification:Proof_diagnostics.t -> ?contracts:bool -> ?unit_renames:(string * string) list ->
  ?held:bool -> ?stage_objects:bool -> ?leases:Build_cache.lease list ref ->
  ?on_event:(int -> event -> unit) ->
  sources:string list -> c_sources:string list ->
  directory:string -> unit -> (output, string) result

val inspect :
  ?verification:Proof_diagnostics.t ->
  tools:Pkg_toolchain.t -> scope:scope -> wrapping:Ocpkg_format.wrapping ->
  exports:string list -> ?rewriter:Rewriter.t -> sources:string list -> directory:string ->
  rewrite:(Parsetree.structure -> Parsetree.structure) ->
  interface:(modname:string -> Typedtree.signature -> unit) ->
  implementation:(modname:string -> Typedtree.implementation -> unit) ->
  unit -> (unit, string) result
