(** Semantic queries share the workspace checker, including wrapped units and PPX. *)
val run : Pkg_project.t -> ?compact:bool -> ?bits:int -> json:bool -> string -> string -> (string, string) result
