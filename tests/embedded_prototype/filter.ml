type t = { low : int; high : int; active : bool }

external ( > ) : int -> int -> bool = "%gtint"
external ( >= ) : int -> int -> bool = "%geint"

let create low high = { low; high; active = false }

let step state sample =
  let active = if state.active then sample > state.low else sample >= state.high in
  { state with active }, active
