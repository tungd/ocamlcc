type t = { low : int; high : int; active : bool }

external ( > ) : int -> int -> bool = "%gtint"
external ( >= ) : int -> int -> bool = "%geint"

let[@inline never] make_state low high active = { low; high; active }

let create low high = make_state low high false

let step state sample =
  let low = state.low in
  let high = state.high in
  let active = if state.active then sample > low else sample >= high in
  make_state low high active, active
