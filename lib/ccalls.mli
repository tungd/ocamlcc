(* The external registry: every C external the compiler or its analyses know
   by name (see the header of [ccalls.ml] for the ownership contract). *)

type abi = {
  argc : int;      (* declared arity of the external *)
  raises : bool;   (* stores to [ocamlcc_exn_slot] on failure *)
  yields : bool;   (* can suspend the current fiber *)
}

type lowering =
  | Call of abi  (** a runtime function, called through the boxed ABI *)
  | Alias of string  (** another name for a registered [Call] *)
  | Described  (** known to the analyses, never the target of [Anf.Ccall] *)

(** What a call reaches outside the program's own memory. *)
type access = Pure | Clock | Filesystem | Network

(** What a call does to a descriptor or channel: its result is a new one, or
    its first argument is used or closed. Checked openers carry their arity.
    Negative descriptors and null pointers are failure results. *)
type handle = Opens | Borrows | Closes | Checked_fd of int | Checked_pointer of int

val find_opt : string -> abi option
(** The known ABI of a C external, if it is a registered [Call]. *)

val find : string -> abi
(** [find name] returns the registered ABI, or the conservative default for
    unknown user externals ([argc = 0; raises = true; yields = true]). *)

val is_known : string -> bool
(** [true] iff [name] is a registered [Call]. Unknown [caml_*] primitives must
    not be lowered to [Ccall]. *)

val canonical : string -> string
(** The call an alias stands for, or the name itself. *)

val returns_imm : string -> bool
(** [true] iff [name] is guaranteed to return a tagged immediate value
    (integer, boolean, or unit). *)

val libm : string -> int -> string option
(** The libm function a float primitive computes on that many unboxed doubles. *)

val access : string -> access option
val handle : string -> handle option
(** [None] when nothing is known, including for unregistered names. *)

val entries : unit -> (string * lowering) list
(** Every registered name, in order. *)
