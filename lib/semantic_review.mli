(** Compare the working workspace with a Git revision. [inspect] receives
    the current project path or a temporary source-only snapshot. *)
val run :
  root:string -> revision:string -> compact:bool -> json:bool ->
  inspect:(string -> (Semantic_index.t, string) result) ->
  (string, string) result
