(* Administrative Normal Form (ANF) middle-end IR.

   Every non-trivial subexpression is bound to a named [Ident.t] so
   downstream passes (Perceus ARC dup/drop/reuse, exception lowering, and
   QBE codegen) see explicit evaluation order, liveness boundaries, and
   tail-call positions. ARC may fuse an immutable projection into a read
   operand while keeping its owner live. *)

type const_item =
  | C_int of int
  | C_char of char
  | C_string of string
  | C_float of float
  | C_int32 of int32
  | C_int64 of int64
  | C_nativeint of nativeint
  | C_float_array of float list
  | C_block of int * const_item list

type exception_effect = No_raise | Finalizer_raise | May_raise

type atom =
  | Var of Ident.t
  | MutVar of Ident.t
  | ModuleSlot of Ident.t * Lambda.value_kind
  | BorrowedField of int * atom
      (** Read-only operand introduced by ARC. Its base stays live through
          the operation that reads it. It carries no reference of its own. *)
  | Int of int
  | Char of char
  | String of string
  | Float of float
  | Int32 of int32
  | Int64 of int64
  | Nativeint of nativeint
  | ConstFloatArray of float list
  | ConstBlock of int * const_item list
  | Unit

type float_arithmetic = Addf | Subf | Mulf | Divf

type integer_arithmetic = Add_int | Sub_int | Mul_int | Div_int | Rem_int | And_int | Or_int | Xor_int

type integer_shift = Left_shift | Logical_right | Arithmetic_right

type binop =
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | And
  | Or
  | Xor
  | Lsl
  | Lsr
  | Asr
  | Cmp of Lambda.integer_comparison
  | Compare_ints
  | Isout
  | Compare_floats

type unop =
  | Neg
  | Not
  | Offset of int
  | Isint
  | String_length
  | Array_length

type bigarray_access = {
  operation : [ `Get | `Set ];
  rank : int;
  kind : Lambda.bigarray_kind;
  layout : Lambda.bigarray_layout;
  checked : bool;
}

(* Unboxed scalars are compiler temporaries. Only scalar operations can consume them. *)
type scalar_rep = Double_scalar | Integer_scalar of Lambda.boxed_integer

(* Map stdlib OCaml float math primitives to raw C libm double symbols. *)
let float_math_primitive sym argc =
  match argc, sym with
  | 1, "caml_sqrt_float" -> Some "sqrt"
  | 1, "caml_floor_float" -> Some "floor"
  | 1, "caml_ceil_float" -> Some "ceil"
  | 1, "caml_exp_float" -> Some "exp"
  | 1, "caml_exp2_float" -> Some "exp2"
  | 1, "caml_expm1_float" -> Some "expm1"
  | 1, "caml_log_float" -> Some "log"
  | 1, "caml_log10_float" -> Some "log10"
  | 1, "caml_log2_float" -> Some "log2"
  | 1, "caml_log1p_float" -> Some "log1p"
  | 1, "caml_sin_float" -> Some "sin"
  | 1, "caml_cos_float" -> Some "cos"
  | 1, "caml_tan_float" -> Some "tan"
  | 1, "caml_asin_float" -> Some "asin"
  | 1, "caml_acos_float" -> Some "acos"
  | 1, "caml_atan_float" -> Some "atan"
  | 1, "caml_sinh_float" -> Some "sinh"
  | 1, "caml_cosh_float" -> Some "cosh"
  | 1, "caml_tanh_float" -> Some "tanh"
  | 1, "caml_asinh_float" -> Some "asinh"
  | 1, "caml_acosh_float" -> Some "acosh"
  | 1, "caml_atanh_float" -> Some "atanh"
  | 1, "caml_cbrt_float" -> Some "cbrt"
  | 1, "caml_erf_float" -> Some "erf"
  | 1, "caml_erfc_float" -> Some "erfc"
  | 1, "caml_trunc_float" -> Some "trunc"
  | 1, "caml_round_float" -> Some "round"
  | 2, "caml_fmod_float" -> Some "fmod"
  | 2, "caml_copysign_float" -> Some "copysign"
  | 2, "caml_power_float" -> Some "pow"
  | 2, "caml_atan2_float" -> Some "atan2"
  | 2, "caml_hypot_float" -> Some "hypot"
  | 2, "caml_nextafter_float" -> Some "nextafter"
  | 3, "caml_fma_float" -> Some "fma"
  | _ -> None

type integer_relation = Predicate of Lambda.integer_comparison | Three_way

type scalar_operand = Boxed_scalar of atom | Raw_scalar of Ident.t

type scalar_signature = {
  param_reps : scalar_rep option list;
  return_rep : scalar_rep option;
}

type scalar_arg =
  | Boxed_arg of atom
  | Scalar_arg of scalar_rep * scalar_operand

module Byte_store = struct
  type t = Uint16 of atom | Int32 of scalar_operand | Int64 of scalar_operand

  let width = function Uint16 _ -> 2 | Int32 _ -> 4 | Int64 _ -> 8
end

module Byte_load = struct
  type t = Uint16 | Raw_word of Builtins.Byte_access.word
end

module Native_call = struct
  type t = {
    primitive : Primitive.description;
    may_suspend : bool;
  }
end

type value_array_kind = Generic_array | Int_array | Addr_array

let classify_array_kind = function
  | Lambda.Pfloatarray -> `Float
  | Pgenarray -> `Values Generic_array
  | Pintarray -> `Values Int_array
  | Paddrarray -> `Values Addr_array

type field_kind =
  | Immediate_field
  | Immutable_field
  | Mutable_field
  | Loaned_field
      (** Introduced by ARC for a value that is only read, before anything
          can overwrite its field. One thread borrows the value from the
          field. With several threads it needs a reference of its own, so
          ARC still releases it. *)
type block_scan = Scan_all | Scan_if_managed | Scan_none

type reuse = { primary : Ident.t; fallback : Ident.t option }

type cexpr =
  | Atom of atom
  | Binop of binop * atom * atom
  | IntSelect of Builtins.int_selection * atom * atom
  | Unop of unop * atom
  | MakeBlock of int * block_scan * atom list
  | AllocReuse of reuse * int * block_scan * atom list
  | MakeArray of Lambda.array_kind * atom list
  | Field of int * field_kind * atom
  | SetField of int * Lambda.immediate_or_pointer * atom * atom
  | FloatField of int * atom
  | SetFloatField of int * atom * scalar_operand
  | SetBoxedFloatField of int * atom * scalar_operand
  | OffsetRef of int * atom
  | StringGet of bool * atom * atom
  | BytesSet of bool * atom * atom * atom
  | BytesGetN of bool * Byte_load.t * atom * atom
  | BytesSetN of bool * atom * atom * Byte_store.t
  | Bswap16 of atom
  | BswapBint of Lambda.boxed_integer * atom
  | ArrayGet of bool * value_array_kind * atom * atom
  | ArraySet of bool * value_array_kind * atom * atom * atom
  | BigarrayAccess of bigarray_access * atom list
  | ScalarLoad of bigarray_access * atom * atom list
  | ScalarStore of bigarray_access * atom * atom list * scalar_operand
  | ScalarValue of scalar_rep * scalar_operand
  | BoxScalar of scalar_rep * scalar_operand
  | FloatArrayGet of bool * atom * atom
  | FloatArraySet of bool * atom * atom * scalar_operand
  | FloatOfInt of atom
  | IntOfFloat of scalar_operand
  | FloatSign of [ `Neg | `Abs ] * scalar_operand
  | FloatCompare of Lambda.float_comparison * scalar_operand * scalar_operand
  | FloatBinop of float_arithmetic * scalar_operand * scalar_operand
  | FloatMath of string * scalar_operand list
  | IntegerBinop of Lambda.boxed_integer * integer_arithmetic * scalar_operand * scalar_operand
  | IntegerCompare of Lambda.boxed_integer * integer_relation * scalar_operand * scalar_operand
  | IntegerOfInt of Lambda.boxed_integer * atom
  | IntOfInteger of Lambda.boxed_integer * scalar_operand
  | IntegerConvert of Lambda.boxed_integer * Lambda.boxed_integer * scalar_operand
  | IntegerNeg of Lambda.boxed_integer * scalar_operand
  | IntegerShift of Lambda.boxed_integer * integer_shift * scalar_operand * atom
  | CreateBytes of atom
  | MakeArrayInit of atom * atom
  | App of atom * atom list
  | ScalarApp of Ident.t * scalar_signature * scalar_arg list
  | Recur of Ident.t option * atom list
  | KeepAlive of atom list
  | DirectApp of imported_function * atom list
  | DirectScalarApp of imported_function * string * scalar_signature * scalar_arg list
  | Builtin of string * Builtins.arg_kind * atom
  | Ccall of string * atom list
  | PollFinalizers
  | LoopPollDue of atom * atom
  | NativeCcall of Native_call.t * atom list
  | GetGlobal of string
  | ImportDependency of string
  | StoreModuleSlot of Ident.t * atom
  | Fun of lfunction
  | Assign of Ident.t * atom
  | AssignImm of Ident.t * atom
  | ReadScalarSlot of scalar_rep * Ident.t
  | AssignScalar of Ident.t * scalar_rep * scalar_operand

and unicode_validation = Unicode_test | Unicode_check

and imported_function = {
  unit_name : string;
  symbol : string;
  arity : int;
  yields : bool;
  raises : exception_effect;
  returns_immediate : bool;
  borrowed_entry : (string * bool list) option;
  scalar_entry : (string * scalar_signature) option;
  inline_leaf : lfunction option;
  inline_lambda : Lambda.lfunction option;
  inline_init : string option;
  unicode_validation : unicode_validation option;
}

and lfunction = {
  params : (Ident.t * Lambda.value_kind) list;
  return : Lambda.value_kind;
  private_entry : bool;
  closure_owner : Ident.t option;
  periodic_poll : bool;
  loop_scalars : (Ident.t * (scalar_rep * Ident.t)) list;
  scalar_params : (Ident.t * scalar_rep) list;
  return_scalar : scalar_rep option;
  body : aexpr;
}

and rec_binding = {
  id : Ident.t;
  def : lfunction;
}

and aexpr =
  | Halt of atom
  | HaltScalar of Ident.t
  | Let of Ident.t * cexpr * aexpr
  | MutLet of Ident.t * cexpr * aexpr
  | LetJoin of Ident.t * aexpr * aexpr
  | LetRec of rec_binding list * aexpr
  | If of atom * aexpr * aexpr
  | ScalarIf of scalar_rep * atom * aexpr * aexpr
  | Switch of atom * switch_cases
  | StringSwitch of atom * (string * aexpr) list * aexpr option
  | StaticCatch of aexpr * int * Ident.t list * aexpr * scalar_rep option
  | StaticRaise of int * atom list
  | While of aexpr * aexpr
  | For of Ident.t * atom * atom * Asttypes.direction_flag * aexpr
  | TryWith of aexpr * Ident.t * aexpr
  | Raise of Lambda.raise_kind * Ident.t * atom
  | CheckExn of exception_effect * aexpr * aexpr
  | Unwind
  | Retain of Ident.t * aexpr
  | Release of Ident.t * aexpr
  | ReleaseMut of Ident.t * aexpr
  | DropReuse of Ident.t * Ident.t * aexpr
  | FreeReuse of Ident.t * aexpr
  | ShadowPush of Ident.t list * Ident.t list * Ident.t list * aexpr
  | ShadowPop of int * int * aexpr

and switch_cases = {
  result_rep : scalar_rep option;
  consts : (int * aexpr) list;
  blocks : (int * aexpr) list;
  fail : aexpr option;
}

type exports = (int list * imported_function) list

type program = {
  module_ident : Ident.t;
  code : aexpr;
  value_kinds : Lambda.value_kind Ident.Map.t;
  inline_bodies : Lambda.lfunction Ident.Map.t;
  inline_initializers : (string * string) list;
  scalar_workers : (Ident.t * scalar_signature) Ident.Map.t;
  locs : Debuginfo.Scoped_location.t Ident.Map.t;
}
