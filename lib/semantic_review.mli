(** Compare the working workspace with a Git revision. [inspect] receives
    the current project path or a temporary source-only snapshot. *)
val run :
  root:string -> revision:string -> compact:bool -> json:bool ->
  inspect:(string -> (Semantic_index.t * (int * Proof_check.Finding.t list) list, string) result) ->
  (string, string) result
