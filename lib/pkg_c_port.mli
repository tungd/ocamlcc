type t = { cflags : string list; ldflags : string list }

val resolve : ?sysroot:string -> target:Target.t -> package:string -> Ocpkg_format.C_port.t -> (t, string) result
val include_flags : root:string -> Ocpkg_format.C_port.t -> string list
