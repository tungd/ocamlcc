(** Flow-sensitive descriptor and resource ownership analysis independent of ARC lifetime. *)

type role = Opens | Borrows | Closes

type signature = {
  opens_result : bool;
  param_roles : (int * role) list;
}

type result = {
  status : string; (** ["proved"], ["conditional"], ["unsupported"] or ["conflict"] *)
  reason : string;
  paths : string list;
  assumptions : string list;
}

type t

val create : unit -> t
val signature_of_contract : Contracts.t -> signature option
val add_signature : t -> canonical:string -> signature -> unit
val add_import : t -> canonical:string -> cmi:string -> proof:result -> signature -> unit
(** Import a checked declaration, retaining any unsupported body or native assumption. *)
val add_contract : t -> modname:string -> Contracts.t -> unit
val add_implementation : t -> modname:string -> Typedtree.structure -> Types.signature -> unit
val solve : t -> (string * result) list
val find : (string * result) list -> string -> result option
