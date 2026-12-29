(** Range arithmetic for bulk operations and buffered I/O. *)

val valid : int -> int -> int -> bool
(*@ ok = valid pos len capacity
    requires capacity >= 0
    ensures ok = (0 <= pos <= capacity && 0 <= len && len <= capacity - pos)
    ensures ok -> pos + len <= capacity *)

(** A data chunk must advance the stream as well as fit in the buffer. *)
val valid_nonempty : int -> int -> int -> bool
(*@ ok = valid_nonempty pos len capacity
    requires capacity >= 0
    ensures ok = (0 <= pos <= capacity && 0 < len && len <= capacity - pos)
    ensures ok -> pos < pos + len <= capacity *)

val take : int -> int -> int -> int
(*@ n = take cur limit len
    requires 0 <= cur <= limit
    requires 0 <= len
    ensures 0 <= n <= len
    ensures cur + n <= limit
    ensures n = len || cur + n = limit
    ensures (n = 0) = (len = 0 || cur = limit) *)

(** Double the capacity up to [limit], without overflowing the OCaml word. *)
val grow : int -> int -> int
(*@ next = grow capacity limit
    requires 0 <= capacity <= limit
    ensures capacity <= next <= limit
    ensures next - capacity <= capacity
    ensures next = limit || next - capacity = capacity *)
