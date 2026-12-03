include module type of struct include Native_build_types.Link end

val compile_source :
  verbose:bool -> Target.Toolchain.t -> string list -> string -> string ->
  (unit, string) result

val emit_assembly :
  verbose:bool -> ?trace_embedded:bool -> qbe:string option -> Target.t ->
  ssa:string -> asm:string -> (unit, string) result

val update_archive :
  verbose:bool -> Target.Toolchain.t -> string -> string list -> (unit, string) result

val compile_many :
  ?run:((unit -> (string, string) result) list -> (string list, string) result) ->
  verbose:bool -> work_dir:string -> Target.Toolchain.t -> string list ->
  string list -> (string list, string) result

val link : Request.t -> (string, string) result

module Xcframework_slice : module type of struct
  include Native_build_types.Xcframework_slice
end

val xcframework :
  verbose:bool -> output:string -> Xcframework_slice.t list -> (string, string) result
