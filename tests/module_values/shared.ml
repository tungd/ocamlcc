(* Values built at run time, so none of them is static data. *)
module type Ordered = sig type t val compare : t -> t -> int end
module Make (O : Ordered) = struct
  let compare_all xs ys = List.compare O.compare xs ys
  let sort xs = List.sort O.compare xs
end

let order : int -> int -> int =
  let sign = Sys.opaque_identity 1 in fun a b -> sign * Int.compare a b

module Ints = Make (struct type t = int let compare = order end)

let words = List.map string_of_int [1; 2; 3]
let latest = ref (String.make 5 'a')
