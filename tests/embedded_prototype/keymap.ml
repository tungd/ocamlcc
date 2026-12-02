external ( + ) : int -> int -> int = "%addint"
external array_get : 'a array -> int -> 'a = "%array_safe_get"

let layer0 = [| Keycode.KC 4; Keycode.KC 5; Keycode.MO 1; Keycode.Trans |]

let lookup_code idx = Keycode.code_of (array_get layer0 idx)
let eval_default bonus = Keycode.code_of Keycode.default_key + bonus
let make_and_decode c = Keycode.code_of (Keycode.make_kc c)
