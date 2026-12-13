type t

val prepare :
  disabled:bool -> prefer_prebuilt:bool -> prefer_archive:bool ->
  sources:string option -> prebuilt:string option -> work_dir:string ->
  (t, string) result

val build_archive :
  ?parallel:((string * (unit -> (string, string) result)) list -> (string list, string) result) ->
  ?on_step:(int -> int -> string -> unit) -> ?on_compiled:(unit -> unit) ->
  ?cflags:string list -> mode:Build_mode.t -> debug_info:bool -> verbose:bool ->
  ?qbe:string -> target:Target.t -> toolchain:Target.Toolchain.t ->
  directory:string -> destination:string -> string -> (unit, string) result

val prepare_cached :
  ?mode:Build_mode.t ->
  ?debug_info:bool ->
  ?cflags:string list ->
  ?hasher:Build_cache.hasher ->
  ?cache_dir:string ->
  ?compiler:string ->
  ?qbe:string ->
  ?target:Target.t ->
  ?toolchain:Target.Toolchain.t ->
  ?verbose:bool ->
  disabled:bool -> prefer_prebuilt:bool -> prefer_archive:bool ->
  sources:string option -> prebuilt:string option -> work_dir:string -> unit ->
  (t, string) result

val interface_dir : t -> string option
val archive : t -> string option
val imports : t -> string -> Anf.exports option

val link_inputs :
  ?parallel:((string * (unit -> (string, string) result)) list -> (string list, string) result) ->
  ?mode:Build_mode.t ->
  ?debug_info:bool ->
  ?cflags:string list ->
  verbose:bool -> ?qbe:string -> target:Target.t -> toolchain:Target.Toolchain.t ->
  t -> (string list, string) result
