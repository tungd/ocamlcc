val run : json:bool -> (unit -> (unit, string) result) -> (unit, string) result
(** Run a compiler query, rendering one diagnostic report on stdout in JSON mode. *)
