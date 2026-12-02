type t

val create : int -> int -> t [@@embedded.slots 2]
val step : t -> int -> t * bool [@@embedded.slots 1]
