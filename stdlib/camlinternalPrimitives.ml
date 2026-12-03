(* Primitives shared by the early stdlib modules compiled without Stdlib. *)

(* Control and comparison *)
external raise : exn -> 'a = "%raise"
external ( = ) : 'a -> 'a -> bool = "%equal"
external ( <> ) : 'a -> 'a -> bool = "%notequal"
external ( == ) : 'a -> 'a -> bool = "%eq"
external ( < ) : 'a -> 'a -> bool = "%lessthan"
external ( > ) : 'a -> 'a -> bool = "%greaterthan"
external ( <= ) : 'a -> 'a -> bool = "%lessequal"
external ( >= ) : 'a -> 'a -> bool = "%greaterequal"
external ( && ) : bool -> bool -> bool = "%sequand"
external ( || ) : bool -> bool -> bool = "%sequor"
external not : bool -> bool = "%boolnot"
external ignore : 'a -> unit = "%ignore"

(* Integer arithmetic *)
external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( ~- ) : int -> int = "%negint"
external ( * ) : int -> int -> int = "%mulint"
external ( land ) : int -> int -> int = "%andint"
external ( lor ) : int -> int -> int = "%orint"
external ( lxor ) : int -> int -> int = "%xorint"
external ( lsl ) : int -> int -> int = "%lslint"
external ( lsr ) : int -> int -> int = "%lsrint"
external i64_of_int : int -> int64 = "%int64_of_int"
external i64_to_int : int64 -> int = "%int64_to_int"
external i64_add : int64 -> int64 -> int64 = "%int64_add"
external i64_sub : int64 -> int64 -> int64 = "%int64_sub"
external i64_and : int64 -> int64 -> int64 = "%int64_and"
external i64_xor : int64 -> int64 -> int64 = "%int64_xor"
external i64_lsr : int64 -> int -> int64 = "%int64_lsr"
external ( / ) : int -> int -> int = "%divint"

let i64_min_int = -9223372036854775808L

let u64_lt (a : int64) (b : int64) =
  i64_xor a i64_min_int < i64_xor b i64_min_int

let u64_le (a : int64) (b : int64) =
  not (u64_lt b a)

(* Characters and buffers *)
external int_of_char : char -> int = "%identity"
external bytes_length : bytes -> int = "%bytes_length"
external bytes_unsafe_get : bytes -> int -> char = "%bytes_unsafe_get"
external string_length : string -> int = "%string_length"
external string_unsafe_get : string -> int -> char = "%string_unsafe_get"
external char_of_int : int -> char = "%identity"
external bytes_create : int -> bytes = "caml_create_bytes"
external bytes_unsafe_set : bytes -> int -> char -> unit = "%bytes_unsafe_set"
external bytes_unsafe_to_string : bytes -> string = "%bytes_to_string"

external unsafe_fill_bytes : bytes -> int -> int -> char -> unit
  = "ocamlcc_bulk_fill_bytes"

(* Array access *)
external array_length : 'a array -> int = "%array_length"
external array_unsafe_get : 'a array -> int -> 'a = "%array_unsafe_get"
external array_unsafe_set : 'a array -> int -> 'a -> unit = "%array_unsafe_set"
external array_make : int -> 'a -> 'a array = "caml_array_make"
external floatarray_length : floatarray -> int = "%floatarray_length"
external floatarray_unsafe_get : floatarray -> int -> float = "%floatarray_unsafe_get"
external floatarray_unsafe_set : floatarray -> int -> float -> unit = "%floatarray_unsafe_set"
external array_get : 'a array -> int -> 'a = "%array_unsafe_get"

(* Opaque casts *)
external opaque_cast : 'a -> 'b = "%opaque"

let rec rev_append xs acc =
  match xs with [] -> acc | x :: rest -> rev_append rest (x :: acc)

module Mutex : sig
  type t
  val create : unit -> t
  val protect : t -> (unit -> 'a) -> 'a
end = struct
  type t
  external create : unit -> t = "caml_ml_mutex_new"
  external lock : t -> unit = "caml_ml_mutex_lock"
  external unlock : t -> unit = "caml_ml_mutex_unlock"

  let[@inline] protect mutex f =
    lock mutex;
    match f () with
    | value -> unlock mutex; value
    | exception error -> unlock mutex; raise error
end
