type t

val create :
  root:string -> sources:string list -> dependency_sources:string list -> stdlib:string ->
  scope:Pkg_compile.scope -> ?open_module:string ->
  ?rewriter:Pkg_compile.Rewriter.t -> unit -> t

val write : t list -> (unit, string) result
