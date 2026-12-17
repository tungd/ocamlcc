val read_file : string -> string
val memoized : ('key, 'value) Hashtbl.t -> 'key -> (unit -> 'value) -> 'value
val c_identifier : string -> string
val resolve_relative : root:string -> string -> string
val absolute_path : string -> string
val write_file : string -> string -> unit

val write_atomic : string -> string -> unit
(** Publish a complete file by renaming a temporary file in the same directory. *)

val write_if_changed : string -> string -> unit
(** Leave an identical regular file untouched. Publish new contents atomically,
    preserving the permissions of an existing regular file. *)

val clone_file : src:string -> dst:string -> unit
(** Copy [src] to a fresh independent inode at [dst], using filesystem
    copy-on-write cloning when available and atomically replacing [dst]. *)

val mkdir_p : string -> unit
val rm_rf : string -> unit
val with_file_lock : ?mode:Unix.lock_command -> string -> (unit -> 'a) -> 'a
val with_temp_dir : ?temp_dir:string -> string -> (string -> 'a) -> 'a
val unix_error : Unix.error -> string -> string -> string
val io_result : (unit -> ('a, string) result) -> ('a, string) result

val find_in_path : string -> string option
val executable_path : unit -> string
val realpath_or_self : string -> string
val files_with_extensions : string -> string list -> string list

val run_cmd :
  verbose:bool -> ?stdout_file:string -> ?env:string array -> string -> string list ->
  (unit, string) result
(** Run a command directly. Capture stderr for diagnostics on failure. *)

val capture_cmd : string -> string list -> (string, string) result
(** Return trimmed stdout from a successful command. *)

module Result_syntax = Result.Syntax
module Option_syntax = Option.Syntax

module Result_list : sig
  val fold_left : ('a -> 'b -> ('a, 'e) result) -> 'a -> 'b list -> ('a, 'e) result
  val iter : ('a -> (unit, 'e) result) -> 'a list -> (unit, 'e) result
  val map : ('a -> ('b, 'e) result) -> 'a list -> ('b list, 'e) result
end
