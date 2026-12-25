(**************************************************************************)
(*                                                                        *)
(*   Array / Floatarray / Bytes / String bulk operations       *)
(*   Compiled with --nopervasives right after CamlinternalSlice.          *)
(*                                                                        *)
(**************************************************************************)

include CamlinternalPrimitives

external unsafe_blit_bytes : bytes -> int -> bytes -> int -> int -> unit
  = "ocamlcc_bulk_blit_bytes"
external unsafe_blit_string : string -> int -> bytes -> int -> int -> unit
  = "ocamlcc_bulk_blit_bytes"

external unsafe_array_sub : 'a array -> int -> int -> 'a array
  = "ocamlcc_bulk_array_sub"
external unsafe_array_blit : 'a array -> int -> 'a array -> int -> int -> unit
  = "ocamlcc_bulk_array_blit"
external unsafe_array_fill : 'a array -> int -> int -> 'a -> unit
  = "ocamlcc_bulk_array_fill"

external caml_hash : int -> int -> int -> 'a -> int = "caml_hash"

let invalid_arg s = raise (Invalid_argument s)

let check_slice ofs len cap =
  if not (CamlinternalSlice.valid ofs len cap) then
    invalid_arg "index out of bounds"

let check_blit soff slen doff dlen len =
  check_slice soff len slen;
  check_slice doff len dlen

let blit_bytes src soff dst doff len =
  check_blit soff (bytes_length src) doff (bytes_length dst) len;
  unsafe_blit_bytes src soff dst doff len

let blit_string src soff dst doff len =
  check_blit soff (string_length src) doff (bytes_length dst) len;
  unsafe_blit_string src soff dst doff len

let fill_bytes dst off len ch =
  check_slice off len (bytes_length dst);
  unsafe_fill_bytes dst off len ch

external string_equal : string -> string -> bool = "ocamlcc_bulk_equal_bytes"
external bytes_equal : bytes -> bytes -> bool = "ocamlcc_bulk_equal_bytes"
external string_compare : string -> string -> int = "ocamlcc_bulk_compare_bytes"
external bytes_compare : bytes -> bytes -> int = "ocamlcc_bulk_compare_bytes"

let string_hash seed s =
  caml_hash 1 1 seed s

let array_create_float n =
  if n < 0 then invalid_arg "Array.create_float";
  array_make n 0.0

let array_sub a ofs len =
  check_slice ofs len (array_length a);
  if len = 0 then [||]
  else unsafe_array_sub a ofs len

let array_append a1 a2 =
  let n1 = array_length a1 in
  let n2 = array_length a2 in
  if n1 = 0 && n2 = 0 then [||]
  else
    let total = n1 + n2 in
    if total < n1 then invalid_arg "Array.append";
    let seed =
      if n1 > 0 then array_unsafe_get a1 0 else array_unsafe_get a2 0
    in
    let dst = array_make total seed in
    unsafe_array_blit a1 0 dst 0 n1;
    unsafe_array_blit a2 0 dst n1 n2;
    dst

let array_concat lst =
  let rec measure total first = function
    | [] -> total, first
    | a :: tail ->
        let n = array_length a in
        let next = total + n in
        if next < total then invalid_arg "Array.concat";
        let first = if total = 0 && n > 0 then Some a else first in
        measure next first tail
  in
  match measure 0 None lst with
  | _, None -> [||]
  | total, Some first ->
      let dst = array_make total (array_unsafe_get first 0) in
      let rec fill pos = function
        | [] -> dst
        | a :: tail ->
            let n = array_length a in
            unsafe_array_blit a 0 dst pos n;
            fill (pos + n) tail
      in
      fill 0 lst

let array_blit src sofs dst dofs len =
  check_blit sofs (array_length src) dofs (array_length dst) len;
  unsafe_array_blit src sofs dst dofs len

let array_fill dst ofs len v =
  check_slice ofs len (array_length dst);
  unsafe_array_fill dst ofs len v

let floatarray_create (n : int) : floatarray =
  if n < 0 then invalid_arg "Float.Array.create";
  opaque_cast (array_make n 0.0)

let floatarray_make (n : int) (v : float) : floatarray =
  if n < 0 then invalid_arg "Float.Array.make";
  opaque_cast (array_make n v)

let floatarray_sub (a : floatarray) ofs len : floatarray =
  opaque_cast (array_sub (opaque_cast a : float array) ofs len)

let floatarray_append (a1 : floatarray) (a2 : floatarray) : floatarray =
  opaque_cast
    (array_append (opaque_cast a1 : float array) (opaque_cast a2 : float array))

let floatarray_concat (lst : floatarray list) : floatarray =
  opaque_cast (array_concat (opaque_cast lst : float array list))

let floatarray_blit (s : floatarray) so (d : floatarray) dofs l =
  array_blit (opaque_cast s : float array) so (opaque_cast d : float array) dofs l

let floatarray_fill (d : floatarray) ofs len (v : float) =
  array_fill (opaque_cast d : float array) ofs len v
