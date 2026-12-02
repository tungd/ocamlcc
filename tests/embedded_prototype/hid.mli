val checksum : bytes -> int
val make_report : int -> int -> bytes [@@embedded.slots 1]
val sum_keys : int array -> int
val decode_keys : int -> int array [@@embedded.slots 1]
val device_name : unit -> string
