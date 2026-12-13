(* The subset of QBE IL emitted by the compiler. *)

type ty =
  | Word    (* w: 32-bit *)
  | Long    (* l: 64-bit *)
  | Double  (* d: IEEE 754 64-bit float *)

type t =
  | Temp of string      (* %temp *)
  | Global of string    (* $global *)
  | Extern of string    (* extern $global *)
  | Int of int64        (* immediate *)

module Binop = struct
  type t = Add | Sub | Mul | Div | Rem | And | Or | Xor | Shl | Shr | Sar

  let to_string = function
    | Add -> "add"
    | Sub -> "sub"
    | Mul -> "mul"
    | Div -> "div"
    | Rem -> "rem"
    | And -> "and"
    | Or -> "or"
    | Xor -> "xor"
    | Shl -> "shl"
    | Shr -> "shr"
    | Sar -> "sar"
end

module Cmp = struct
  type t = Eq | Ne | Slt | Sle | Sgt | Sge | Ult

  let to_string = function
    | Eq -> "eq"
    | Ne -> "ne"
    | Slt -> "slt"
    | Sle -> "sle"
    | Sgt -> "sgt"
    | Sge -> "sge"
    | Ult -> "ult"
end

module Fcmp = struct
  type t = Feq | Fne | Flt | Fle | Fgt | Fge | Fuo | Fo
end

type load_op = Loadl | Loadw | Loaduh | Loadub | Loadsw | Loaduw | Loadd
type store_op = Storel | Storew | Storeh | Storeb | Stored

type call = { fn : t; args : (ty * t) list }

type inst =
  | Binop of Binop.t * ty * t * t * t  (* %dst =ty %a op %b *)
  | Neg of ty * t * t                  (* %dst =ty neg %a *)
  | Cmp of Cmp.t * ty * t * t * t      (* %dst =ty cmp %a, %b *)
  | Fcmp of Fcmp.t * ty * t * t * t    (* %dst =ty fcmpd %a, %b *)
  | Cast of ty * t * t                 (* %dst =ty cast %a *)
  | Extsw of t * t                     (* %dst =l extsw %a *)
  | Sltof of ty * t * t                (* %dst =d sltof %a *)
  | Dtosi of ty * t * t                (* %dst =ty dtosi %a *)
  | Phi of ty * t * (string * t) list  (* %dst =ty phi @l1 %v1, @l2 %v2 *)
  | Copy of ty * t * t                 (* %dst =ty copy %src *)
  | Load of load_op * ty * t * t       (* %dst =ty loadop %addr *)
  | Store of store_op * t * t          (* storeop %val, %addr *)
  | Atincw of t                        (* atincw %addr *)
  | Atdecw of t * t                    (* %dst =w atdecw %addr *)
  | Alloc8 of t * t                    (* %dst =l alloc8 size *)
  | Call of ty * t * call              (* %dst =ty call $f(...) *)
  | Call_void of call                  (* call $f(...) *)
  | Dbgloc of int * int                (* dbgloc line[, col] *)

type term =
  | Ret of t option
  | Tail_call of call
  | Jmp of string                      (* jmp @label *)
  | Br of t * string * string          (* jnz %c, @tlabel, @flabel *)
  | Hlt                                (* hlt: unreachable / abort *)

type block = { label : string; insts : inst list; term : term }

type func = {
  name : string;      (* global symbol, printed with a $ prefix *)
  export : bool;
  retty : ty option;  (* return class; [None] means a void function *)
  params : (ty * string) list;
  blocks : block list;
}

(* Data definition items; string bytes that need no escaping are grouped. *)
type data_item =
  | D_str of string
  | D_byte of int
  | D_half of int
  | D_word of int32
  | D_long of int64
  | D_ref of string * int64

type data = {
  name : string;      (* global symbol, printed with a $ prefix *)
  export : bool;
  align : int option;
  items : data_item list;
}

type module_ = { funcs : func list; datas : data list }
