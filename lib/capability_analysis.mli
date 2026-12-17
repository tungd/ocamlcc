(** Static capability and call-path analysis over typed OCaml ASTs. *)

type unknown_edge = {
  reason : string;
  path : string list;
}

type summary = {
  capabilities : (Contracts.capability * string list) list;
  unknowns : unknown_edge list;
}

type t

val create : unit -> t

val add_implementation :
  t -> modname:string -> Typedtree.structure -> Types.signature -> unit

type results

val solve : t -> results
val find : results -> string -> summary option
val module_init : results -> string -> summary option
val bindings : results -> (string * summary) list

val format_path : string list -> string
val format_summary : summary -> string
val summary_json : summary -> string
