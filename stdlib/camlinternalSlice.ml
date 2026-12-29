(* Shared by the early stdlib and ARC I/O ports. *)
open CamlinternalPrimitives

let[@inline] valid pos len capacity =
  pos >= 0 && len >= 0 && pos <= capacity - len

let[@inline] valid_nonempty pos len capacity =
  len > 0 && valid pos len capacity

let[@inline] take cur limit len =
  let available = limit - cur in
  if len < available then len else available

let[@inline] grow capacity limit =
  if capacity > limit - capacity then limit else capacity + capacity
