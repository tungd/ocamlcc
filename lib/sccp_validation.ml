open Anf_ir

(* An independent interpreter for the integer fragment. Host int arithmetic
   supplies the low bits. Subtract the target sign bit to recover its
   signed interpretation, including the host-width min_int case. *)
let check ~int_bits ~before ~result =
  if int_bits <> 31 && int_bits <> 63 || int_bits > Sys.int_size then
    invalid_arg "unsupported SCCP validation width";
  let sign = 1 lsl (int_bits - 1) in
  let signed x = (x land (sign - 1)) - (x land sign) in
  let unsigned x = x land ((-1) lsr (Sys.int_size - int_bits)) in
  let exception Invalid of string in
  let reject message = raise (Invalid message) in
  let operand = function
    | Int x when signed x = x -> x
    | Char c -> Char.code c
    | Unit -> 0
    | Int _ -> reject "integer outside target range"
    | _ -> reject "expected a known immediate"
  in
  let compare a b = if a < b then -1 else if a = b then 0 else 1 in
  let binary op a b =
    match op with
    | Add -> a + b | Sub -> a - b | Mul -> a * b
    | (Div | Mod) when b = 0 -> reject "division by zero must raise"
    | Div -> a / b | Mod -> a mod b
    | And -> a land b | Or -> a lor b | Xor -> a lxor b
    | (Lsl | Asr | Lsr) when b < 0 || b >= int_bits -> reject "invalid shift"
    | Lsl -> a lsl b | Asr -> a asr b | Lsr -> unsigned a lsr b
    | Compare_ints -> compare a b
    | Cmp predicate ->
        let c = compare a b in
        Bool.to_int (match predicate with
          | Lambda.Ceq -> c = 0 | Cne -> c <> 0
          | Clt -> c = -1 | Cgt -> c = 1 | Cle -> c <> 1 | Cge -> c <> -1)
    | Isout | Compare_floats -> reject "unsupported binary operation"
  in
  let unary op x =
    match op with
    | Neg -> -x
    | Offset k -> x + k
    | Not when x = 0 || x = 1 -> x lxor 1
    | Isint -> 1
    | Not | String_length | Array_length -> reject "unsupported unary operation"
  in
  try
    let expected = signed (match before with
      | Binop (op, a, b) -> binary op (operand a) (operand b)
      | Unop (op, x) -> unary op (operand x)
      | IntSelect (selection, a, b) ->
          let x = operand a and y = operand b in
          if (x < y) = (selection = Builtins.Min) then x else y
      | _ -> reject "unsupported integer fold")
    in
    if expected = result then Ok ()
    else Error (Printf.sprintf "expected %d, got %d" expected result)
  with Invalid message -> Error message
