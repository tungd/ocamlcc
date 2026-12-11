type os = Darwin | Linux | Ios | Ios_sim | Android | Windows

type t = {
  name : string;
  qbe_target : string;
  os : os;
  arch : string;
}

val detect_host_target : unit -> t
(** Maximum long arguments that can tail-call from an entry with the given
    number of long parameters. Some targets can reuse incoming stack slots. *)
val max_tailcall_args : t -> incoming_arity:int -> int
val resolve : string -> (t, string) result
val is_host : t -> bool
val cache_fields : t -> (string * string) list
val linux_triple : t -> string option
val pic_flags : t -> string list

module Toolchain : sig
  type t = {
    cc_prog : string;
    cc_base_args : string list;
    cc_link_args : string list;
    ar_prog : string;
    ar_base_args : string list;
  }

  val cache_fields : t -> (string * string) list
end

val toolchain :
  ?cc_path:string -> ?ar_path:string -> ?sysroot:string -> t ->
  (Toolchain.t, string) result

val qbe : string option -> (string, string) result
val runtime_sources : string option -> string option
val prebuilt_runtime : single_thread:bool -> string option -> string option
val stdlib_sources : string option -> string option
val prebuilt_stdlib : string option -> string option

val installed_toolchain : unit -> string option
val search_upwards : string -> string option
val cache_dir : ?override:string -> unit -> (string, string) result
