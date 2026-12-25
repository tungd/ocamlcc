(** Checked offsets shared by the archive reader and worker protocol. *)

val advance : int -> int -> int -> int option
(*@ next = advance used size limit
    requires 0 <= limit
    ensures Option.is_some next = (0 <= used <= limit && 0 <= size <= limit - used)
    ensures Option.is_some next -> used <= Option.get next <= limit
    ensures Option.is_some next -> Option.get next - used = size
    ensures Option.is_some next -> ((used < Option.get next) = (size > 0)) *)

val padding : int -> int
(*@ pad = padding size
    requires 0 <= size <= 268435456
    ensures 0 <= pad < 512
    ensures (size + pad) mod 512 = 0 *)

val octal_digit : int -> int -> int -> int option
(*@ next = octal_digit current digit limit
    requires 7 <= limit
    requires 0 <= current <= limit
    requires 0 <= digit < 8
    ensures Option.is_some next =
      (current < limit / 8 || (current = limit / 8 && digit <= limit mod 8))
    ensures Option.is_some next -> 0 <= Option.get next <= limit
    ensures Option.is_some next -> Option.get next = current * 8 + digit *)

(** [space] is the separator after the decimal record length. A record must
    have room for the separator, some content and the final newline. *)
val pax_end : int -> int -> int -> int -> int option
(*@ stop = pax_end at space length size
    requires 0 <= at <= space < size <= 268435456
    ensures Option.is_some stop = (space - at + 3 <= length <= size - at)
    ensures Option.is_some stop -> space + 2 < Option.get stop <= size
    ensures Option.is_some stop -> Option.get stop - at = length *)
