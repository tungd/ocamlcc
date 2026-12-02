type cmd =
  | Idle
  | Reset
  | Set of int
  | Range of int * int

type chain =
  | Nil
  | Cons of int * chain

external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( * ) : int -> int -> int = "%mulint"
external ( / ) : int -> int -> int = "%divint"
external ( mod ) : int -> int -> int = "%modint"
external ( land ) : int -> int -> int = "%andint"
external ( lor ) : int -> int -> int = "%orint"
external ( lxor ) : int -> int -> int = "%xorint"
external ( lsl ) : int -> int -> int = "%lslint"
external ( lsr ) : int -> int -> int = "%lsrint"
external ( asr ) : int -> int -> int = "%asrint"
external ( ~- ) : int -> int = "%negint"
external not : bool -> bool = "%boolnot"
external compare : int -> int -> int = "%compare"
external ( <= ) : int -> int -> bool = "%leint"
external array_get : 'a array -> int -> 'a = "%array_safe_get"
external array_len : 'a array -> int = "%array_length"
external string_get : string -> int -> char = "%string_safe_get"
external string_len : string -> int = "%string_length"
external char_code : char -> int = "%identity"

let keymap = [| Set 4; Set 5; Range (10, 25); Idle |]
let device_name = "rp2040-kb"

let keymap_len () = array_len keymap
let name_byte i = char_code (string_get device_name i)
let name_len () = string_len device_name

let make_set x = Set x
let make_range lo hi = Range (lo, hi)

let eval cmd acc =
  match cmd with
  | Idle | Reset -> acc
  | Set x -> acc + x
  | Range (lo, hi) -> acc + (hi - lo)

let lookup_eval i acc = eval (array_get keymap i) acc

let arith a b =
  let s = (a - b) * (a + 1) in
  let q = s / b in
  let r = s mod b in
  let m = ((q land 255) lxor (r lsl 2)) lsr 1 in
  let k = (-m) asr 1 in
  let c = compare a b in
  if not (a <= b) then k + c else k - c

let rec sum_to n acc =
  if n <= 0 then acc else sum_to (n - 1) (acc + n)

let rec build_chain n acc =
  if n <= 0 then acc else build_chain (n - 1) (Cons (n, acc))

let rec sum_chain xs acc =
  match xs with
  | Nil -> acc
  | Cons (x, tl) -> sum_chain tl (acc + x)
