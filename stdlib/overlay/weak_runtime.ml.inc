external create_raw : int -> 'a t = "ocamlcc_weak_create"
external length : 'a t -> int = "ocamlcc_weak_length"
external set_raw : 'a t -> int -> 'a option -> unit = "ocamlcc_weak_set"
external get_raw : 'a t -> int -> 'a option = "ocamlcc_weak_get"
external get_copy_raw : 'a t -> int -> 'a option = "ocamlcc_weak_get_copy"
external check_raw : 'a t -> int -> bool = "ocamlcc_weak_check"
external blit_raw : 'a t -> int -> 'a t -> int -> int -> unit = "caml_weak_blit"

let create l =
  if not (0 <= l && l <= Sys.max_array_length) then
    invalid_arg "Weak.create";
  create_raw l

let set e o x = set_raw e o x
let get e o = get_raw e o
let get_copy e o = get_copy_raw e o
let check e o = check_raw e o

let blit e1 o1 e2 o2 l =
  if l < 0 || o1 < 0 || o1 > length e1 - l
     || o2 < 0 || o2 > length e2 - l
  then invalid_arg "Weak.blit"
  else if l <> 0 then blit_raw e1 o1 e2 o2 l
