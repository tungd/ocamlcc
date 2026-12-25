(** Static capability and call-path analysis over typed OCaml ASTs. *)

type unknown_edge = {
  reason : string;
  path : string list;
}

type summary = {
  capabilities : (Contracts.capability * string list) list;
  unknowns : unknown_edge list;
  assumptions : string list;
}

type t

val create : unit -> t

val add_implementation :
  t -> modname:string -> Typedtree.structure -> Types.signature -> unit

val add_import : t -> canonical:string -> display:string -> summary -> unit

type results

val solve : ?fingerprints:bool -> t -> results
(** Skip transitive body hashes with [~fingerprints:false] when the consumer
    only needs summaries. [definition_fingerprint] then returns [None]. *)
val find : results -> string -> summary option
val module_init : results -> string -> summary option
val native_externals : results -> string -> string list
val definition_fingerprint : results -> string -> string option
val bindings : results -> (string * summary) list

val format_path : string list -> string
val format_summary : summary -> string
val summary_json : summary -> string
