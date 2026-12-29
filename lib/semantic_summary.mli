(** Compact shared summary format across context, impact, diff, and prove. *)

type t = {
  symbol : string;
  fact : string;
  status : string;
  location : Location.t option;
  path : string option;
  caller_count : int;
  test_count : int;
}

val format_loc : Location.t -> string
val format_compact : t -> string
val to_json : t -> string
