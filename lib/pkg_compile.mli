include module type of struct include Pkg_build_types.Compile end

val compile :
  tools:Pkg_toolchain.t -> scope:scope -> wrapping:Ocpkg_format.wrapping ->
  exports:string list -> ?cache:string -> ?cflags:string list ->
  ?rewriter:Rewriter.t -> ?source_path:(string -> string) ->
  ?unit_renames:(string * string) list ->
  ?held:bool -> ?on_event:(int -> event -> unit) ->
  sources:string list -> c_sources:string list ->
  directory:string -> unit -> (output, string) result
