(** Check selected interface contracts against typed implementations. *)
val run : Pkg_project.t -> string list -> (unit, string) result
