(* Code generation for numeric values in boxed and scalar representations. *)

open Codegen_ctx
open Qbe_il

let load_double b (v : t) : t =
  emit_load b "fval" Loadd Double v

let box_double b (d : t) : t =
  let dst = emit_call b "fbox" Long { fn = Global "ocamlcc_alloc_float"; args = [ (Double, d) ] } in
  mark_heap b dst

let bint_spec : Lambda.boxed_integer -> ty * int32 * int64 = function
  | Pint32 -> (Word, custom_kind_int32, 31L)
  | Pint64 -> (Long, custom_kind_int64, 63L)
  | Pnativeint -> (Long, custom_kind_nativeint, 63L)

let unbox_bint b bi (v : t) : t =
  let ty, _, _ = bint_spec bi in
  let op = match ty with Word -> Loadw | Long | Double -> Loadl in
  emit_load b "bi" op ty v

let box_bint b bi (raw : t) : t =
  let ty, kind, _ = bint_spec bi in
  let bits =
    match ty with
    | Word ->
        define_temp b "bext" (fun dst -> Extsw (dst, raw))
    | Long | Double -> raw
  in
  let dst =
    define_temp b "bbox" (fun dst -> Call (Long, dst, { fn = Global "ocamlcc_alloc_custom";
           args = [ (Long, Int (Int64.of_int32 kind)); (Long, bits) ] })) in
  mark_heap b dst

let guarded_div_mod b ~boxed_width ~operand_ty ~result_ty ~wrap ~failure qop lhs rhs =
  let prefix = if boxed_width then "bdiv" else "div" in
  let ok = fresh_label b (prefix ^ "_ok") in
  let signed_overflow =
    if boxed_width then
      let check = fresh_label b "bdiv_chk" in
      let negative_one = fresh_label b "bdiv_m1" in
      Some (check, negative_one)
    else None
  in
  let zero = fresh_label b (prefix ^ "_zero") in
  let done_ = fresh_label b (prefix ^ "_done") in
  let nonzero = emit_cmp b (prefix ^ "_nz") Ne operand_ty rhs (Int 0L) in
  let nonzero_label = Option.fold ~none:ok ~some:fst signed_overflow in
  close_block b (Br (nonzero, nonzero_label, zero));
  Option.iter (fun (check, negative_one) ->
    start_block b check;
    let minus_one = emit_cmp b "ism1" Eq operand_ty rhs (Int (-1L)) in
    close_block b (Br (minus_one, negative_one, ok))) signed_overflow;
  let result label emit_result =
    start_block b label;
    let value = emit_result () in
    let exit = open_label b in
    close_block b (Jmp done_);
    exit, value
  in
  let success = result ok (fun () -> wrap (emit_binop b (prefix ^ "r") qop operand_ty lhs rhs)) in
  let overflow = Option.map (fun (_, label) ->
    result label (fun () ->
      let raw = match qop with
        | Binop.Div -> emit_binop b "bdivneg" Sub operand_ty (Int 0L) lhs
        | _ -> Int 0L
      in
      wrap raw)) signed_overflow in
  let error = result zero (fun () ->
    let ex = emit_load b "divex" Loadl Long (Global "ocamlcc_global_Division_by_zero") in
    emit b (Call_void { fn = Global "ocamlcc_set_exn"; args = [Long, ex] });
    failure) in
  start_block b done_;
  emit_phi b (prefix ^ "v") result_ty (success :: Option.to_list overflow @ [error])

let tagged_div_mod b qop lhs rhs =
  let left = untag b lhs in
  let right = untag b rhs in
  match rhs with
  | Int n when n <> 1L -> retag b (emit_binop b "divr" qop Long left right)
  | _ ->
      guarded_div_mod b ~boxed_width:false ~operand_ty:Long ~result_ty:Long
        ~wrap:(retag b) ~failure:unit_const qop left right

let compile_bint_div_mod b bi qop lhs rhs =
  let ty, _, _ = bint_spec bi in
  guarded_div_mod b ~boxed_width:true ~operand_ty:ty ~result_ty:ty
    ~wrap:Fun.id ~failure:(Int 0L) qop lhs rhs

let compile_raw_bint_shift b bi qop ua cv : t =
  let ty, _, mask = bint_spec bi in
  let uc = untag b cv in
  let shw = define_temp b "shw" (fun dst -> Copy (Word, dst, uc)) in
  let shm = define_temp b "shm" (fun dst -> Binop (And, Word, dst, shw, Int mask)) in
  emit_binop b "bsh" qop ty ua shm

let float_compare b (cmp : Lambda.float_comparison) lhs rhs =
  let fop, negate =
    match cmp with
    | CFeq -> (Fcmp.Feq, false)
    | CFneq -> (Fcmp.Fne, false)
    | CFlt -> (Fcmp.Flt, false)
    | CFle -> (Fcmp.Fle, false)
    | CFgt -> (Fcmp.Fgt, false)
    | CFge -> (Fcmp.Fge, false)
    | CFnlt -> (Fcmp.Flt, true)
    | CFnle -> (Fcmp.Fle, true)
    | CFngt -> (Fcmp.Fgt, true)
    | CFnge -> (Fcmp.Fge, true)
  in
  let raw = define_temp b "fcmp" (fun dst -> Fcmp (fop, Long, dst, lhs, rhs)) in
  let fin =
    if not negate then raw
    else
      emit_binop b "fninv" Xor Long raw (Int 1L)
  in
  retag b fin

let integer_compare b kind relation lhs rhs =
  let ty, _, _ = bint_spec kind in
  let compare op =
    emit_cmp b "bcmp" op ty lhs rhs
  in
  let raw =
    match relation with
    | Anf.Predicate cmp -> compare (cmp_of_ocaml cmp)
    | Three_way ->
        let gt = compare Sgt in
        let lt = compare Slt in
        emit_binop b "bcdiff" Sub Word gt lt
  in
  let extended = define_temp b "bcmp_l" (fun dst -> Extsw (dst, raw)) in
  retag b extended

let float_binop b op lhs rhs =
  let qop =
    match op with
    | Anf.Addf -> Binop.Add
    | Subf -> Binop.Sub
    | Mulf -> Binop.Mul
    | Divf -> Binop.Div
  in
  emit_binop b "fop" qop Double lhs rhs

let qbe_integer_arithmetic : Anf.integer_arithmetic -> Binop.t = function
  | Add_int -> Add | Sub_int -> Sub | Mul_int -> Mul
  | Div_int -> Div | Rem_int -> Rem
  | And_int -> And | Or_int -> Or | Xor_int -> Xor

let qbe_integer_shift : Anf.integer_shift -> Binop.t = function
  | Left_shift -> Shl | Logical_right -> Shr | Arithmetic_right -> Sar

let narrow_integer b raw =
  define_temp b "int_word" (fun dst -> Copy (Word, dst, raw))

let extend_integer b raw =
  define_temp b "int_long" (fun dst -> Extsw (dst, raw))

let integer_of_int b kind value =
  let raw = untag b value in
  match kind with
  | Lambda.Pint32 -> narrow_integer b raw
  | Pint64 | Pnativeint -> raw

let int_of_integer b kind raw =
  let long = match kind with
    | Lambda.Pint32 -> extend_integer b raw
    | Pint64 | Pnativeint -> raw
  in
  retag b long

let convert_integer b (src : Lambda.boxed_integer) (dst : Lambda.boxed_integer) raw =
  match src, dst with
  | Lambda.Pint32, (Pint64 | Pnativeint) -> extend_integer b raw
  | (Pint64 | Pnativeint), Pint32 -> narrow_integer b raw
  | _ -> raw

let float_of_int b value =
  let raw = untag b value in
  define_temp b "fofint" (fun dst -> Sltof (Double, dst, raw))

let int_of_float b value =
  let raw = define_temp b "ioff" (fun dst -> Dtosi (Long, dst, value)) in
  retag b raw

let float_sign b op value =
  match op with
  | `Neg ->
      define_temp b "fneg" (fun dst -> Neg (Double, dst, value))
  | `Abs ->
      let bits = define_temp b "fbits" (fun dst -> Cast (Long, dst, value)) in
      let masked = emit_binop b "fabsm" And Long bits (Int 0x7fffffffffffffffL) in
      define_temp b "fabsd" (fun dst -> Cast (Double, dst, masked))

let scalar_access_symbol op (access : Anf.bigarray_access) =
  let kind =
    match access.kind with
    | Lambda.Pbigarray_float32 -> "float32"
    | Pbigarray_float64 -> "float64"
    | Pbigarray_int32 -> "int32"
    | Pbigarray_int64 | Pbigarray_native_int -> "int64"
    | _ -> assert false
  in
  Printf.sprintf "ocamlcc_ba_%s_%s_%d" op kind access.rank

let scalar_type = function
  | Anf.Double_scalar -> Double
  | Integer_scalar kind -> let ty, _, _ = bint_spec kind in ty

let scalar_store = function
  | Double -> Stored
  | Word -> Storew
  | Long -> Storel

let compare_floats b lhs rhs =
  emit_call b "fcmp_v" Long { fn = Global "caml_compare"; args = [(Long, lhs); (Long, rhs)] }

let integer_binop b kind arithmetic lhs rhs =
  let qop = qbe_integer_arithmetic arithmetic in
  match arithmetic with
  | Anf.Div_int | Rem_int -> compile_bint_div_mod b kind qop lhs rhs
  | Add_int | Sub_int | Mul_int | And_int | Or_int | Xor_int ->
      emit_binop b "integer_op" qop (scalar_type (Integer_scalar kind)) lhs rhs

let integer_shift b kind shift lhs count =
  compile_raw_bint_shift b kind (qbe_integer_shift shift) lhs count

let integer_neg b kind value =
  emit_binop b "integer_neg" Sub (scalar_type (Integer_scalar kind)) (Int 0L) value

let load_bigarray b access args =
  let ty = scalar_type (Option.get (Anf.scalar_rep access.Anf.kind)) in
  define_temp b "scalar_load" (fun dst -> Call (ty, dst, { fn = Global (scalar_access_symbol "get" access); args }))

let store_bigarray b access args rep value =
  emit b (Call_void { fn = Global (scalar_access_symbol "set" access);
                      args = args @ [scalar_type rep, value] });
  unit_const
