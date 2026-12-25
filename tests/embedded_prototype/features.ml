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
external array_set : 'a array -> int -> 'a -> unit = "%array_safe_set"
external array_make : int -> 'a -> 'a array = "caml_array_make"
external array_len : 'a array -> int = "%array_length"
external string_get : string -> int -> char = "%string_safe_get"
external string_len : string -> int = "%string_length"
external bytes_create : int -> bytes = "caml_create_bytes"
external bytes_set : bytes -> int -> char -> unit = "%bytes_safe_set"
external bytes_get : bytes -> int -> char = "%bytes_safe_get"
external bytes_len : bytes -> int = "%bytes_length"
external char_code : char -> int = "%identity"
external char_of_int : int -> char = "%identity"
external ( < ) : int -> int -> bool = "%ltint"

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

type counter = { mutable count : int; limit : int }
type 'a ref = { mutable contents : 'a }

let make_counter limit = { count = 0; limit }

let bump_counter c =
  if c.count < c.limit then c.count <- c.count + 1;
  c.count

let array_loop_sum n =
  let a = array_make 4 10 in
  let acc = { contents = 0 } in
  for i = 0 to n do
    array_set a i (array_get a i + i);
    acc.contents <- acc.contents + array_get a i
  done;
  acc.contents

external host_read_matrix : unit -> int = "host_read_matrix"
external host_send_report : bytes -> unit = "host_send_report"

let hid_packet_checksum mods k0 k1 =
  let b = bytes_create 8 in
  bytes_set b 0 (char_of_int mods);
  bytes_set b 2 (char_of_int k0);
  bytes_set b 3 (char_of_int k1);
  char_code (bytes_get b 0)
  + char_code (bytes_get b 1)
  + char_code (bytes_get b 2)
  + char_code (bytes_get b 3)
  + bytes_len b

let poll_and_send () =
  let m = host_read_matrix () in
  let b = bytes_create 4 in
  bytes_set b 0 (char_of_int (m land 255));
  bytes_set b 1 (char_of_int ((m lsr 8) land 255));
  host_send_report b;
  m

type pair = { a : int; b : int }

let inc x = x + 1
let add2 x y = x + y
let apply_twice f x = f (f x)
let make_adder k = fun x -> x + k
let make_pair_adder p = fun x -> x + p.a + p.b

let test_closures x =
  let r1 = apply_twice inc x in
  let add3 = add2 3 in
  let r2 = add3 10 + add3 20 in
  let r3 = make_adder 10 5 in
  let f = make_pair_adder { a = 2; b = 3 } in
  let r4 = f 7 + f 8 in
  r1 + r2 + r3 + r4

let[@tail_mod_cons] rec scale k = function
  | Nil -> Nil
  | Cons (x, rest) -> let y = k * x in Cons (y, scale k rest)

let rec add_chain acc = function Nil -> acc | Cons (x, rest) -> add_chain (acc + x) rest

let test_tail_mod_cons () = add_chain 0 (scale 3 (Cons (1, Cons (2, Cons (4, Nil)))))
