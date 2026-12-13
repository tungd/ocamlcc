val fingerprint :
  ?hasher:Build_cache.hasher -> string -> string -> (string * string, string) result
val find_in : dirs:string list -> filenames:string list -> string option
val optional_file :
  ?hasher:Build_cache.hasher -> (string * string) list -> name:string -> prefix:string -> string ->
  ((string * string) list, string) result
val fingerprints :
  ?hasher:Build_cache.hasher -> parsed:Ppx.Prepared.t -> resolve_name:(string -> string) ->
  find:(string -> string option) ->
  sidecars:((string * string) list -> name:string -> prefix:string ->
            ((string * string) list, string) result) ->
  imports:(name:string -> string -> string list) -> Dep_graph.Step.t ->
  ((string * string) list, string) result
