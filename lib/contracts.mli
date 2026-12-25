(** Optional contracts attached to top-level [.mli] value declarations. *)
type sort = Int | Bool | Unit | Array of sort | Option of sort | Other

type capability = Clock | Filesystem | Network

val capability_name : capability -> string
val capability_of_name : string -> capability option
val compare_capability : capability -> capability -> int

type needs_clause = { caps : capability list; loc : Location.t }
type name_set_clause = { names : string list; loc : Location.t }

type op =
  | Add | Sub | Mul | Div | Mod
  | Lt | Le | Gt | Ge | Eq | Ne
  | And | Or | Implies

type expr =
  | Var of string
  | Integer of int
  | Boolean of bool
  | Bin of op * expr * expr
  | Not of expr
  | Neg of expr
  | Length of expr
  | Select of expr * expr
  | Old_select of expr * expr
  | Disjoint of expr * expr
  | Is_some of expr
  | Get of expr

type clause = { expr : expr; loc : Location.t }

type t = {
  name : string;
  args : (string * sort) list;
  result : string;
  returns : sort;
  needs : needs_clause option;
  writes : name_set_clause option;
  opens : name_set_clause option;
  borrows : name_set_clause option;
  closes : name_set_clause option;
  requires : clause list;
  ensures : clause list;
  loc : Location.t;
}

val collect : filename:string -> string -> t list * (Location.t * string) list
(** Return the valid clauses and independent errors in source order. *)

val parse : filename:string -> string -> (t list, string) result
(** Read and typecheck [(*@ ... *)] contracts in OCaml interface source. *)

val canonical : t -> string
(** Render the contract deterministically for review independently of source positions. *)

val instrument : t list -> Parsetree.structure -> (Parsetree.structure, string) result
(** Add executable checks at the boundary of the exported functions. *)
