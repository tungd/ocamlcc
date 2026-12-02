external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( land ) : int -> int -> int = "%andint"
external ( lsr ) : int -> int -> int = "%lsrint"
external bytes_create : int -> bytes = "caml_create_bytes"
external bytes_set : bytes -> int -> char -> unit = "%bytes_safe_set"
external bytes_get : bytes -> int -> char = "%bytes_safe_get"
external bytes_len : bytes -> int = "%bytes_length"
external array_get : 'a array -> int -> 'a = "%array_safe_get"
external array_len : 'a array -> int = "%array_length"
external char_of_int : int -> char = "%identity"
external int_of_char : char -> int = "%identity"

type 'a ref = { mutable contents : 'a }

let checksum b =
  let n = bytes_len b in
  let acc = { contents = 0 } in
  for i = 0 to n - 1 do
    acc.contents <- acc.contents + int_of_char (bytes_get b i)
  done;
  acc.contents

let make_report mods k0 =
  let b = bytes_create 8 in
  bytes_set b 0 (char_of_int mods);
  bytes_set b 2 (char_of_int k0);
  b

let sum_keys arr =
  let n = array_len arr in
  let acc = { contents = 0 } in
  for i = 0 to n - 1 do
    acc.contents <- acc.contents + array_get arr i
  done;
  acc.contents

let decode_keys packed =
  [| packed land 255; (packed lsr 8) land 255; (packed lsr 16) land 255 |]

let device_name () = "rp2040-hid"
