(**************************************************************************)
(*                                                                        *)
(*   Pure OCaml integer formatting and parsing for ocamlcc                *)
(*   Compiled with --nopervasives right after CamlinternalPrimitives.   *)
(*                                                                        *)
(**************************************************************************)

include CamlinternalPrimitives

external i64_neg : int64 -> int64 = "%int64_neg"
external i64_mul : int64 -> int64 -> int64 = "%int64_mul"
external i64_div : int64 -> int64 -> int64 = "%int64_div"
external i64_rem : int64 -> int64 -> int64 = "%int64_mod"
external i64_of_int32 : int32 -> int64 = "%int64_of_int32"
external i64_to_int32 : int64 -> int32 = "%int64_to_int32"
external i64_of_nativeint : nativeint -> int64 = "%int64_of_nativeint"
external i64_to_nativeint : int64 -> nativeint = "%int64_to_nativeint"

let u64_divmod10 (u : int64) : int64 * int =
  if u >= 0L then (i64_div u 10L, i64_to_int (i64_rem u 10L))
  else
    let q = i64_div (i64_lsr u 1) 5L in
    let r = i64_sub u (i64_mul q 10L) in
    (q, i64_to_int r)

let digit_char upper d =
  if d < 10 then char_of_int (48 + d)
  else if upper then char_of_int (65 + d - 10)
  else char_of_int (97 + d - 10)

type unsigned_width = Word | Bits32 | Bits64

module Format_spec = struct
  type radix = Decimal | Octal | Hex of bool
  type conversion = Signed | Unsigned of radix

  type t = {
    flags : int;
    width : int;
    precision : int option;
    conversion : conversion;
  }

  let left = 1
  let plus = 2
  let space = 4
  let alternate = 8
  let zero = 16

  (* Not local to [read]: each evaluation of a local exception takes a new id
     from a counter that all threads share. *)
  exception Invalid_format

  let has spec flag = spec.flags land flag <> 0

  let read fmt =
    let len = string_length fmt in
    let at i = if i < len then string_unsafe_get fmt i else '\000' in
    let rec flags i set =
      let bit = match at i with
        | '-' -> left | '+' -> plus | ' ' -> space | '#' -> alternate | '0' -> zero
        | _ -> 0
      in
      if bit = 0 then i, set else flags (i + 1) (set lor bit)
    in
    let rec number i n =
      if n > 1000000 then raise Invalid_format;
      match at i with
      | '0' .. '9' as c -> number (i + 1) (n * 10 + int_of_char c - 48)
      | _ -> i, n
    in
    try
      if at 0 <> '%' then raise Invalid_format;
      let i, flags = flags 1 0 in
      let i, width = number i 0 in
      let i, precision =
        if at i <> '.' then i, None else
          let next, p = number (i + 1) 0 in
          next, Some p
      in
      let i = match at i with
        | 'l' when at (i + 1) = 'l' -> i + 2
        | 'l' | 'L' | 'n' -> i + 1
        | _ -> i
      in
      if i <> len - 1 then raise Invalid_format;
      let conversion = match at i with
        | 'd' | 'i' -> Signed
        | 'u' -> Unsigned Decimal
        | 'o' -> Unsigned Octal
        | 'x' -> Unsigned (Hex false)
        | 'X' -> Unsigned (Hex true)
        | _ -> raise Invalid_format
      in
      Some { flags; width; precision; conversion }
    with Invalid_format -> None
end

let unsigned_bits width v =
  match width with
  | Word -> i64_and v 0x7FFFFFFFFFFFFFFFL
  | Bits32 -> i64_and v 0xFFFFFFFFL
  | Bits64 -> v

let format_u64 fmt (v : int64) width =
  let open Format_spec in
  match read fmt with
  | None -> ""
  | Some spec ->
      let radix, magnitude, prefix =
        match spec.conversion with
        | Signed ->
            if v < 0L then Decimal, i64_neg v, "-"
            else Decimal, v, (if has spec plus then "+" else if has spec space then " " else "")
        | Unsigned radix ->
            let magnitude = unsigned_bits width v in
            let prefix = match radix with
              | Hex upper when has spec alternate && magnitude <> 0L ->
                  if upper then "0X" else "0x"
              | _ -> ""
            in
            radix, magnitude, prefix
      in
      let upper = match radix with Hex true -> true | _ -> false in
      let rec digits u n acc =
        if u = 0L then n, acc
        else
          let q, r = match radix with
            | Decimal -> u64_divmod10 u
            | Octal -> i64_lsr u 3, i64_to_int (i64_and u 7L)
            | Hex _ -> i64_lsr u 4, i64_to_int (i64_and u 15L)
          in
          digits q (n + 1) (digit_char upper r :: acc)
      in
      let count, digits =
        if magnitude <> 0L then digits magnitude 0 []
        else if spec.precision = Some 0 then 0, [] else 1, ['0']
      in
      let precision = match spec.precision with Some n -> n | None -> 0 in
      let zeros =
        if precision > count then precision - count
        else if radix = Octal && has spec alternate && digits <> ['0'] then 1
        else 0
      in
      let n = string_length prefix in
      let length = n + zeros + count in
      let pad = if spec.width > length then spec.width - length else 0 in
      let left, zero, right =
        if has spec left then 0, zeros, pad
        else if has spec zero && spec.precision = None then 0, zeros + pad, 0
        else pad, zeros, 0
      in
      let out = bytes_create (length + pad) in
      let fill pos len ch = if len <> 0 then unsafe_fill_bytes out pos len ch in
      fill 0 left ' ';
      for i = 0 to n - 1 do bytes_unsafe_set out (left + i) (string_unsafe_get prefix i) done;
      fill (left + n) zero '0';
      let rec write i = function
        | [] -> fill i right ' '
        | c :: rest -> bytes_unsafe_set out i c; write (i + 1) rest
      in
      write (left + n + zero) digits;
      bytes_unsafe_to_string out

let format_int fmt n = format_u64 fmt (i64_of_int n) Word
let format_int32 fmt n = format_u64 fmt (i64_of_int32 n) Bits32
let format_int64 fmt n = format_u64 fmt n Bits64
let format_nativeint fmt n = format_u64 fmt (i64_of_nativeint n) Bits64

let parse_digit c =
  let k = int_of_char c in
  if k >= 48 && k <= 57 then k - 48
  else if k >= 65 && k <= 90 then k - 55
  else if k >= 97 && k <= 122 then k - 87
  else -1

let max_div_base base =
  if base = 10 then (1844674407370955161L, 5)
  else if base = 16 then (0x0fffffffffffffffL, 15)
  else if base = 8 then (0x1fffffffffffffffL, 7)
  else (0x7fffffffffffffffL, 1)

let parse_u64 (s : string) (err_msg : string) : bool * bool * int64 =
  let len = string_length s in
  if len = 0 then raise (Failure err_msg);
  let c0 = string_unsafe_get s 0 in
  let neg, i =
    if c0 = '-' then (true, 1)
    else if c0 = '+' then (false, 1)
    else (false, 0)
  in
  if i >= len then raise (Failure err_msg);
  let base, unsigned_mode, i =
    if i + 1 < len && string_unsafe_get s i = '0' then
      match string_unsafe_get s (i + 1) with
      | 'x' | 'X' -> (16, true, i + 2)
      | 'o' | 'O' -> (8, true, i + 2)
      | 'b' | 'B' -> (2, true, i + 2)
      | 'u' | 'U' -> (10, true, i + 2)
      | _ -> (10, false, i)
    else (10, false, i)
  in
  let limit_q, limit_r = max_div_base base in
  let base64 = i64_of_int base in
  let rec loop pos seen acc =
    if pos >= len then
      if not seen then raise (Failure err_msg) else acc
    else
      let c = string_unsafe_get s pos in
      if c = '_' then
        if not seen then raise (Failure err_msg) else loop (pos + 1) seen acc
      else
        let d = parse_digit c in
        if d < 0 || d >= base then raise (Failure err_msg)
        else if u64_lt limit_q acc || (acc = limit_q && d > limit_r) then
          raise (Failure err_msg)
        else
          let next = i64_add (i64_mul acc base64) (i64_of_int d) in
          loop (pos + 1) true next
  in
  let uv = loop i false 0L in
  (neg, unsigned_mode, uv)

let parse_integer width s error =
  let negative, unsigned, magnitude = parse_u64 s error in
  let sign_bit = match width with
    | Word -> 0x4000000000000000L
    | Bits32 -> 0x80000000L
    | Bits64 -> i64_min_int
  in
  let limit =
    if unsigned then i64_sub (i64_add sign_bit sign_bit) 1L
    else if negative then sign_bit
    else i64_sub sign_bit 1L
  in
  if not (u64_le magnitude limit) then raise (Failure error);
  if negative then i64_neg magnitude else magnitude

let parse_int s = i64_to_int (parse_integer Word s "int_of_string")
let parse_int32 s = i64_to_int32 (parse_integer Bits32 s "Int32.of_string")
let parse_int64 s = parse_integer Bits64 s "Int64.of_string"
let parse_nativeint s = i64_to_nativeint (parse_integer Bits64 s "Nativeint.of_string")
