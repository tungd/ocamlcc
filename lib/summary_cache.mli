(** Per-definition cache for static capability and assumption obligations. *)

type entry = {
  status : string;
  reason : string;
  via : string list;
  forbidden : string list;
  unknowns : string list;
  assumptions : string list;
}

type t

val analysis_version : string
val create : root:string -> (t, string) result
val key :
  target_bits:int ->
  symbol:string ->
  contract:string ->
  body_digest:string ->
  imports_digest:string ->
  string

val lookup : t -> key:string -> entry option
val store : t -> key:string -> entry -> unit
