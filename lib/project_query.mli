(** Semantic queries share the workspace checker, including wrapped units and PPX. *)
val run : Pkg_project.t -> json:bool -> string -> string -> (string, string) result
