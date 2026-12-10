include module type of struct include Qbe_types end

val to_string : ?pic:bool -> ?dbgfile:string -> ?name:(string -> string) -> module_ -> string

val emit_module : ?pic:bool -> ?dbgfile:string -> ?name:(string -> string) -> (string -> unit) -> module_ -> unit
(** Emit SSA in data-then-function order. The sink consumes each chunk as it is rendered. *)

module Names : sig
  type t = { temp_counter : int; label_counter : int }
end

val optimize_blocks : ?optimize:bool -> Names.t -> block list -> block list * Names.t
(** Simplify branch conditions, merge tails, and split wide phi nodes. Take the fresh-name
    counters from the caller and return their updated values. *)
