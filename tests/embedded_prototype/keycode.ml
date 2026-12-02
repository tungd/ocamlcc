type key =
  | KC of int
  | MO of int
  | Trans

external ( + ) : int -> int -> int = "%addint"

let default_key = KC 4

let code_of k =
  match k with
  | KC c -> c
  | MO l -> l + 100
  | Trans -> 0

let make_kc c = KC c
