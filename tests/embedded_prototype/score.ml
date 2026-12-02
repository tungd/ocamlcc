external ( + ) : int -> int -> int = "%addint"

let[@inline never] sum pair =
  match pair with x, y -> x + y

let[@inline never] identity pair = pair

let run input =
  let pair = input, input + 1 in
  let alias = identity pair in
  sum pair + sum pair + sum alias
