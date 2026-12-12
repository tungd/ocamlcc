module Certificate : sig
  module Path : sig type t = Local of Ident.t | Field of t * int end
  module Length : sig type t = Array | Bytes | Bigarray end
  module Symbol : sig
    type t =
      | Zero
      | Path of Path.t
      | Length of Length.t * Path.t
      | Offset of t * int64
  end
  module Term : sig
    type t = Constant of int | Symbol of Symbol.t | Sized_array of Path.t * int
  end

  type fact = { left : Term.t; right : Term.t; bound : int64 }
  type goal = {
    int_bits : int;
    facts : fact list;
    index : Term.t;
    length : Term.t;
    width : int;
  }

  type step = { destination : Symbol.t; weight : int64 }
  type proof = { offsets : (Symbol.t * step list) list; path : step list }
  type t = { lower : proof; upper : proof }

  val verify : goal -> t -> bool
  (** Replay a proof of [0 <= index && index + width <= length] given the
      supplied lexical facts. A step means [destination - source <= weight],
      where the source is the previous destination. Offset witnesses are
      ordered so that no proof can use its own no-wrap conclusion. *)
end

val remove_redundant_checks :
  ?int_bits:int ->
  ?is_array_initializer:(Lambda.lambda -> bool) ->
  ?byte_access:(Lambda.lambda -> Builtins.Byte_access.t option) ->
  ?on_validated:(Certificate.goal -> Certificate.t -> unit) ->
  Lambda.lambda ->
  Lambda.lambda
(** Turn guarded indexing into unchecked indexing when current branch and
    loop bounds prove the entire access lies within its receiver. *)
