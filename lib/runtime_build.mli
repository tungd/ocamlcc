module Request : module type of struct include Native_build_types.Runtime end

val link_inputs :
  ?parallel:((string * (unit -> (string, string) result)) list -> (string list, string) result) ->
  ?mode:Build_mode.t ->
  ?debug_info:bool ->
  ?extra_cflags:string list ->
  ?hasher:Build_cache.hasher ->
  ?cache_dir:string ->
  Request.t -> (string list, string) result
(** Select the runtime profile and prepare its link inputs for the target. *)
