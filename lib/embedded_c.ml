type output = { source : string; header : string }

exception Unsupported of string

let unsupported feature = raise (Unsupported feature)

let fragment identifier =
  let out = Buffer.create (String.length identifier) in
  String.iter (function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' as c -> Buffer.add_char out c
    | c -> Printf.bprintf out "_%02x" (Char.code c)) identifier;
  Buffer.contents out

let name id = "v_" ^ fragment (Ident.unique_name id)
let prefix modname = "ocamlcc_embedded_" ^ fragment modname
let exported_name_str modname val_name = prefix modname ^ "_" ^ fragment val_name
let exported_name modname id = exported_name_str modname (Ident.name id)

type const_pool = {
  mutable next_id : int;
  mutable defs : string list;
  mutable values : string Ident.Map.t;
}

let create_const_pool () =
  { next_id = 0; defs = []; values = Ident.Map.empty }

let rec arrow_arity ty =
  match Types.get_desc ty with
  | Types.Tarrow (_, _, res, _) -> 1 + arrow_arity res
  | Types.Tpoly (t, _) -> arrow_arity t
  | _ -> 0

let load_imported_slots cmis =
  let tbl = Hashtbl.create 32 in
  List.iter (fun (mod_name, cmi_path) ->
    let cmi = Cmi_format.read_cmi cmi_path in
    let slot = ref 0 in
    List.iter (function
      | Types.Sig_value (id, vd, _) ->
          (match vd.Types.val_kind with
          | Types.Val_prim _ -> ()
          | _ ->
              let sym = exported_name_str mod_name (Ident.name id) in
              let arity = arrow_arity vd.Types.val_type in
              Hashtbl.replace tbl (mod_name, !slot) (sym, arity);
              incr slot)
      | Types.Sig_module _ | Types.Sig_typext _ | Types.Sig_class _ -> incr slot
      | Types.Sig_type _ | Types.Sig_modtype _ | Types.Sig_class_type _ -> ())
      cmi.Cmi_format.cmi_sign) cmis;
  tbl

let int_literal n =
  if n < -1073741824 || n > 1073741823 then
    unsupported "integer literal outside the signed 31-bit range";
  Printf.sprintf "OCAMLCC_EMBEDDED_CONST_INT(UINT32_C(0x%lx))" (Int32.of_int n)

let char_literal c =
  Printf.sprintf "OCAMLCC_EMBEDDED_CONST_INT(UINT32_C(0x%x))" (Char.code c)

let emit_const_string pool s =
  let len = String.length s in
  if len > 65535 then unsupported "string literal longer than 65535 bytes";
  let cid = pool.next_id in
  pool.next_id <- cid + 1;
  let sym = Printf.sprintf "c_str_%d" cid in
  let b = Buffer.create (128 + len * 6) in
  Printf.bprintf b
    "\nstatic const struct {\n\
    \    struct ocamlcc_embedded_header hdr;\n\
    \    uint8_t bytes[%d];\n\
     } %s = {\n\
    \    { OCAMLCC_EMBEDDED_REFS_IMMORTAL, OCAMLCC_EMBEDDED_TAG_STRING, OCAMLCC_EMBEDDED_FLAG_BYTES, %d, 0xffffu },\n\
    \    { " (len + 1) sym len;
  for i = 0 to len - 1 do
    Printf.bprintf b "0x%02x, " (Char.code s.[i])
  done;
  Buffer.add_string b "0x00 }\n};\n";
  pool.defs <- Buffer.contents b :: pool.defs;
  Printf.sprintf "OCAMLCC_EMBEDDED_CONST_PTR(&%s)" sym

let emit_const_block pool tag field_exprs =
  if tag < 0 || tag > 255 then unsupported "constant block tag outside 0..255";
  let len = List.length field_exprs in
  if len > 65535 then unsupported "constant block longer than 65535 fields";
  let cid = pool.next_id in
  pool.next_id <- cid + 1;
  let sym = Printf.sprintf "c_blk_%d" cid in
  let def =
    if len = 0 then
      Printf.sprintf
        "\nstatic const struct {\n\
        \    struct ocamlcc_embedded_header hdr;\n\
         } %s = {\n\
        \    { OCAMLCC_EMBEDDED_REFS_IMMORTAL, %d, OCAMLCC_EMBEDDED_FLAG_FIELDS, 0, 0xffffu }\n\
         };\n" sym tag
    else
      Printf.sprintf
        "\nstatic const struct {\n\
        \    struct ocamlcc_embedded_header hdr;\n\
        \    ocamlcc_embedded_value fields[%d];\n\
         } %s = {\n\
        \    { OCAMLCC_EMBEDDED_REFS_IMMORTAL, %d, OCAMLCC_EMBEDDED_FLAG_FIELDS, %d, 0xffffu },\n\
        \    { %s }\n\
         };\n"
        len sym tag len (String.concat ", " field_exprs)
  in
  pool.defs <- def :: pool.defs;
  Printf.sprintf "OCAMLCC_EMBEDDED_CONST_PTR(&%s)" sym

let rec const_item pool : Anf.const_item -> string = function
  | C_int n -> int_literal n
  | C_char c -> char_literal c
  | C_string s -> emit_const_string pool s
  | C_block (tag, items) ->
      let fields = List.map (const_item pool) items in
      emit_const_block pool tag fields
  | _ -> unsupported "constant value"

  let const_atom_opt pool : Anf.atom -> string option = function
    | Unit -> Some "OCAMLCC_EMBEDDED_CONST_INT(0)"
  | Int n -> Some (int_literal n)
  | Char c -> Some (char_literal c)
  | String s -> Some (emit_const_string pool s)
  | ConstBlock (tag, items) ->
      let fields = List.map (const_item pool) items in
      Some (emit_const_block pool tag fields)
  | Var id | ModuleSlot (id, _) -> Ident.Map.find_opt id pool.values
  | _ -> None

type destination = Return | Assign of Ident.t

type emit_ctx = {
  pool : const_pool;
  arities : int Ident.Map.t;
  all_arities : int Ident.Map.t;
  imported_slots : (string * int, string * int) Hashtbl.t;
  extern_decls : (string, int) Hashtbl.t;
  global_mods : string Ident.Map.t;
  imported_fns : (string * int) Ident.Map.t;
  max_fields : int ref;
  extra_decls : Buffer.t;
  extra_consts : Buffer.t;
  extra_defs : Buffer.t;
  top_closures : (Ident.t, string) Hashtbl.t;
  imported_closures : (string, string) Hashtbl.t;
  next_closure : int ref;
  self_id : Ident.t;
  self_params : Ident.t list option;
  next_label : int ref;
}

let record_extern ctx sym arity =
  Hashtbl.replace ctx.extern_decls sym arity

let valid_c_ident s =
  let len = String.length s in
  if len = 0 then false
  else if len >= 5 && String.sub s 0 5 = "caml_" then false
  else
    let is_start = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false in
    let is_cont = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false in
    is_start s.[0] &&
    let rec loop i = if i = len then true else is_cont s.[i] && loop (i + 1) in
    loop 1

let is_tagged_repr = function
  | Primitive.Same_as_ocaml_repr -> true
  | _ -> false

let note_fields ctx n =
  if n > !(ctx.max_fields) then ctx.max_fields := n

let emit_const_closure ctx thunk_name arity =
  let cid = !(ctx.next_closure) in
  incr ctx.next_closure;
  let sym = Printf.sprintf "c_clos_%d" cid in
  Printf.bprintf ctx.extra_consts
    "\nstatic const struct ocamlcc_embedded_const_closure %s = {\n\
    \    { OCAMLCC_EMBEDDED_REFS_IMMORTAL, OCAMLCC_EMBEDDED_TAG_CLOSURE, OCAMLCC_EMBEDDED_FLAG_CLOSURE, 2, 0xffffu },\n\
    \    %s,\n\
    \    OCAMLCC_EMBEDDED_CONST_INT(%d)\n\
     };\n"
    sym thunk_name arity;
  Printf.sprintf "OCAMLCC_EMBEDDED_CONST_PTR(&%s)" sym

let ensure_top_closure ctx id arity =
  match Hashtbl.find_opt ctx.top_closures id with
  | Some expr -> expr
  | None ->
      let thunk = "t_" ^ name id in
      Printf.bprintf ctx.extra_decls
        "static ocamlcc_embedded_value %s(ocamlcc_embedded_value c_clos, const ocamlcc_embedded_value *c_args);\n"
        thunk;
      let args = List.init arity (fun i -> Printf.sprintf "c_args[%d]" i) in
      Printf.bprintf ctx.extra_defs
        "\nstatic ocamlcc_embedded_value %s(ocamlcc_embedded_value c_clos, const ocamlcc_embedded_value *c_args)\n\
         {\n\
        \    ocamlcc_embedded_release(c_clos);\n\
        \    (void)c_args;\n\
        \    return %s(%s);\n\
         }\n"
        thunk (name id) (String.concat ", " args);
      let expr = emit_const_closure ctx thunk arity in
      Hashtbl.replace ctx.top_closures id expr;
      expr

let ensure_imported_closure ctx sym arity =
  match Hashtbl.find_opt ctx.imported_closures sym with
  | Some expr -> expr
  | None ->
      record_extern ctx sym arity;
      let cid = !(ctx.next_closure) in
      incr ctx.next_closure;
      let thunk = Printf.sprintf "t_imp_%d" cid in
      Printf.bprintf ctx.extra_decls
        "static ocamlcc_embedded_value %s(ocamlcc_embedded_value c_clos, const ocamlcc_embedded_value *c_args);\n"
        thunk;
      let args = List.init arity (fun i -> Printf.sprintf "c_args[%d]" i) in
      Printf.bprintf ctx.extra_defs
        "\nstatic ocamlcc_embedded_value %s(ocamlcc_embedded_value c_clos, const ocamlcc_embedded_value *c_args)\n\
         {\n\
        \    ocamlcc_embedded_release(c_clos);\n\
        \    (void)c_args;\n\
        \    return %s(%s);\n\
         }\n"
        thunk sym (String.concat ", " args);
      let expr = emit_const_closure ctx thunk arity in
      Hashtbl.replace ctx.imported_closures sym expr;
      expr

let rec atom ctx : Anf.atom -> string = function
  | Var id ->
      (match Ident.Map.find_opt id ctx.pool.values with
      | Some expr -> expr
      | None ->
          match Ident.Map.find_opt id ctx.all_arities with
          | Some arity -> ensure_top_closure ctx id arity
          | None ->
              match Ident.Map.find_opt id ctx.imported_fns with
              | Some (sym, arity) -> ensure_imported_closure ctx sym arity
              | None -> name id)
  | MutVar id -> name id
  | ModuleSlot (id, _) ->
      (match Ident.Map.find_opt id ctx.pool.values with
      | Some expr -> expr
      | None ->
          match Ident.Map.find_opt id ctx.all_arities with
          | Some arity -> ensure_top_closure ctx id arity
          | None -> unsupported "module slot")
  | Unit -> "OCAMLCC_EMBEDDED_CONST_INT(0)"
  | Int n -> int_literal n
  | Char c -> char_literal c
  | String s -> emit_const_string ctx.pool s
  | ConstBlock (tag, items) ->
      let fields = List.map (const_item ctx.pool) items in
      emit_const_block ctx.pool tag fields
  | BorrowedField (slot, Var g) when Ident.Map.mem g ctx.global_mods ->
      let mod_name = Ident.Map.find g ctx.global_mods in
      (match Hashtbl.find_opt ctx.imported_slots (mod_name, slot) with
      | Some (sym, 0) ->
          record_extern ctx sym 0;
          Printf.sprintf "%s()" sym
      | Some (sym, arity) -> ensure_imported_closure ctx sym arity
      | _ -> unsupported "imported module slot")
  | BorrowedField (slot, owner) ->
      Printf.sprintf "ocamlcc_embedded_field(%s, %d)" (atom ctx owner) slot
  | _ -> unsupported "value"

let comparison : Lambda.integer_comparison -> string = function
  | Ceq -> "==" | Cne -> "!=" | Clt -> "<" | Cgt -> ">" | Cle -> "<=" | Cge -> ">="

let computation ctx : Anf.cexpr -> string =
  let atom = atom ctx in
  function
  | Atom value -> atom value
  | Binop (Add, a, b) -> Printf.sprintf "ocamlcc_embedded_add(%s, %s)" (atom a) (atom b)
  | Binop (Sub, a, b) -> Printf.sprintf "ocamlcc_embedded_sub(%s, %s)" (atom a) (atom b)
  | Binop (Mul, a, b) -> Printf.sprintf "ocamlcc_embedded_mul(%s, %s)" (atom a) (atom b)
  | Binop (Div, a, b) -> Printf.sprintf "ocamlcc_embedded_div(%s, %s)" (atom a) (atom b)
  | Binop (Mod, a, b) -> Printf.sprintf "ocamlcc_embedded_mod(%s, %s)" (atom a) (atom b)
  | Binop (And, a, b) -> Printf.sprintf "ocamlcc_embedded_and(%s, %s)" (atom a) (atom b)
  | Binop (Or, a, b) -> Printf.sprintf "ocamlcc_embedded_or(%s, %s)" (atom a) (atom b)
  | Binop (Xor, a, b) -> Printf.sprintf "ocamlcc_embedded_xor(%s, %s)" (atom a) (atom b)
  | Binop (Lsl, a, b) -> Printf.sprintf "ocamlcc_embedded_lsl(%s, %s)" (atom a) (atom b)
  | Binop (Lsr, a, b) -> Printf.sprintf "ocamlcc_embedded_lsr(%s, %s)" (atom a) (atom b)
  | Binop (Asr, a, b) -> Printf.sprintf "ocamlcc_embedded_asr(%s, %s)" (atom a) (atom b)
  | Binop (Compare_ints, a, b) ->
      Printf.sprintf "ocamlcc_embedded_compare_ints(%s, %s)" (atom a) (atom b)
  | Binop (Isout, a, b) ->
      Printf.sprintf "ocamlcc_embedded_isout(%s, %s)" (atom a) (atom b)
  | Binop (Cmp op, a, b) ->
      Printf.sprintf "ocamlcc_embedded_int(ocamlcc_embedded_to_int(%s) %s ocamlcc_embedded_to_int(%s))"
        (atom a) (comparison op) (atom b)
  | Unop (Neg, a) -> Printf.sprintf "ocamlcc_embedded_neg(%s)" (atom a)
  | Unop (Not, a) -> Printf.sprintf "ocamlcc_embedded_not(%s)" (atom a)
  | Unop (Offset k, a) ->
      if k < -1073741824 || k > 1073741823 then
        unsupported "integer offset outside the signed 31-bit range";
      Printf.sprintf "ocamlcc_embedded_offset(%s, INT32_C(%d))" (atom a) k
  | Unop (Isint, a) -> Printf.sprintf "ocamlcc_embedded_isint(%s)" (atom a)
  | Unop (String_length, a) -> Printf.sprintf "ocamlcc_embedded_string_length(%s)" (atom a)
  | Unop (Array_length, a) -> Printf.sprintf "ocamlcc_embedded_array_length(%s)" (atom a)
  | StringGet (checked, s, i) ->
      Printf.sprintf "ocamlcc_embedded_string_get(%s, %s, %s)"
        (atom s) (atom i) (if checked then "true" else "false")
  | ArrayGet (checked, _, arr, i) ->
      Printf.sprintf "ocamlcc_embedded_array_get(%s, %s, %s)"
        (atom arr) (atom i) (if checked then "true" else "false")
  | IntSelect (Builtins.Min, a, b) ->
      Printf.sprintf "(ocamlcc_embedded_to_int(%s) <= ocamlcc_embedded_to_int(%s) ? %s : %s)"
        (atom a) (atom b) (atom a) (atom b)
  | IntSelect (Builtins.Max, a, b) ->
      Printf.sprintf "(ocamlcc_embedded_to_int(%s) >= ocamlcc_embedded_to_int(%s) ? %s : %s)"
        (atom a) (atom b) (atom a) (atom b)
  | Field (slot, kind, owner) ->
      let load = match kind with
        | Anf.Immediate_field -> "ocamlcc_embedded_field"
        | _ -> "ocamlcc_embedded_field_owned"
      in
      Printf.sprintf "%s(%s, %d)" load (atom owner) slot
  | SetField (slot, _, owner, v) ->
      Printf.sprintf "ocamlcc_embedded_set_field(%s, %d, %s)" (atom owner) slot (atom v)
  | OffsetRef (k, r) ->
      if k < -1073741824 || k > 1073741823 then
        unsupported "integer offset outside the signed 31-bit range";
      Printf.sprintf "ocamlcc_embedded_offset_ref(%s, INT32_C(%d))" (atom r) k
  | ArraySet (checked, _, arr, idx, v) ->
      Printf.sprintf "ocamlcc_embedded_array_set(%s, %s, %s, %s)"
        (atom arr) (atom idx) (atom v) (if checked then "true" else "false")
  | CreateBytes len ->
      Printf.sprintf "ocamlcc_embedded_bytes_create(%s)" (atom len)
  | BytesSet (checked, b, idx, ch) ->
      Printf.sprintf "ocamlcc_embedded_bytes_set(%s, %s, %s, %s)"
        (atom b) (atom idx) (atom ch) (if checked then "true" else "false")
  | MakeArrayInit (len, init) ->
      Printf.sprintf "ocamlcc_embedded_array_make(%s, %s)" (atom len) (atom init)
  | MakeArray (_, []) ->
      "ocamlcc_embedded_block(0, 0)"
  | MakeArray (_, (_ :: _ as elems)) ->
      let n = List.length elems in
      note_fields ctx n;
      let args = String.concat ", " (List.map atom elems) in
      Printf.sprintf "ocamlcc_embedded_block(%d, (const ocamlcc_embedded_value[]){%s})" n args
  | MakeBlock (tag, _, []) when tag >= 0 && tag <= 255 ->
      Printf.sprintf "ocamlcc_embedded_block_tagged(%d, 0, 0)" tag
  | MakeBlock (tag, _, (_ :: _ as fields)) when tag >= 0 && tag <= 255 ->
      let n = List.length fields in
      note_fields ctx n;
      let args = String.concat ", " (List.map atom fields) in
      if tag = 0 then
        Printf.sprintf "ocamlcc_embedded_block(%d, (const ocamlcc_embedded_value[]){%s})" n args
      else
        Printf.sprintf "ocamlcc_embedded_block_tagged(%d, %d, (const ocamlcc_embedded_value[]){%s})"
          tag n args
  | AllocReuse ({ primary; fallback }, tag, _, (_ :: _ as fields)) when tag >= 0 && tag <= 255 ->
      let n = List.length fields in
      note_fields ctx n;
      let fallback_expr = match fallback with None -> "0" | Some id -> name id in
      let args = String.concat ", " (List.map atom fields) in
      if tag = 0 then
        Printf.sprintf "ocamlcc_embedded_alloc_reuse(%s, %s, %d, (const ocamlcc_embedded_value[]){%s})"
          (name primary) fallback_expr n args
      else
        Printf.sprintf
          "ocamlcc_embedded_alloc_reuse_tagged(%s, %s, %d, %d, (const ocamlcc_embedded_value[]){%s})"
          (name primary) fallback_expr tag n args
  | App (Var target, _) when Ident.same target ctx.self_id ->
      unsupported "computation"
  | App (Var id, args) when Ident.Map.find_opt id ctx.arities = Some (List.length args) ->
      Printf.sprintf "%s(%s)" (name id) (String.concat ", " (List.map atom args))
  | App (Var id, args) when Ident.Map.mem id ctx.imported_fns ->
      let sym, arity = Ident.Map.find id ctx.imported_fns in
      if List.length args = arity then begin
        record_extern ctx sym arity;
        Printf.sprintf "%s(%s)" sym (String.concat ", " (List.map atom args))
      end else
        let clos = ensure_imported_closure ctx sym arity in
        let n = List.length args in
        if n = 0 then Printf.sprintf "ocamlcc_embedded_apply(%s, 0, 0)" clos
        else Printf.sprintf "ocamlcc_embedded_apply(%s, %d, (const ocamlcc_embedded_value[]){%s})"
          clos n (String.concat ", " (List.map atom args))
  | App (BorrowedField (slot, Var g), args) when Ident.Map.mem g ctx.global_mods ->
      let mod_name = Ident.Map.find g ctx.global_mods in
      (match Hashtbl.find_opt ctx.imported_slots (mod_name, slot) with
      | Some (sym, arity) when List.length args = arity ->
          record_extern ctx sym arity;
          Printf.sprintf "%s(%s)" sym (String.concat ", " (List.map atom args))
      | Some (sym, arity) ->
          let clos = ensure_imported_closure ctx sym arity in
          let n = List.length args in
          if n = 0 then Printf.sprintf "ocamlcc_embedded_apply(%s, 0, 0)" clos
          else Printf.sprintf "ocamlcc_embedded_apply(%s, %d, (const ocamlcc_embedded_value[]){%s})"
            clos n (String.concat ", " (List.map atom args))
      | None -> unsupported "imported module call")
  | App (callee, args) ->
      let n = List.length args in
      if n = 0 then Printf.sprintf "ocamlcc_embedded_apply(%s, 0, 0)" (atom callee)
      else Printf.sprintf "ocamlcc_embedded_apply(%s, %d, (const ocamlcc_embedded_value[]){%s})"
        (atom callee) n (String.concat ", " (List.map atom args))
  | NativeCcall ({ primitive = pd; _ }, args) ->
      let sym = if pd.Primitive.prim_native_name <> "" then pd.prim_native_name else pd.prim_name in
      if not (valid_c_ident sym) then
        unsupported ("external C symbol " ^ sym);
      if not (is_tagged_repr pd.prim_native_repr_res
              && List.for_all is_tagged_repr pd.prim_native_repr_args) then
        unsupported "unboxed external C ABI";
      record_extern ctx sym (List.length args);
      Printf.sprintf "%s(%s)" sym (String.concat ", " (List.map atom args))
  | LoopPollDue _ | KeepAlive _ ->
      "OCAMLCC_EMBEDDED_CONST_INT(0)"
  | _ -> unsupported "computation"

let rec is_tail_return res = function
  | Anf.Halt (Anf.Var v) -> Ident.same res v
  | Anf.CheckExn (_, _, next) | Anf.Let (_, Anf.PollFinalizers, next) ->
      is_tail_return res next
  | _ -> false

let rec has_self_recur self_id : Anf.aexpr -> bool = function
  | Let (_, Recur _, _) -> true
  | Let (res, App (Var target, _), tail)
    when Ident.same target self_id && is_tail_return res tail -> true
  | Let (_, _, next) | MutLet (_, _, next) | Retain (_, next) | Release (_, next)
  | ReleaseMut (_, next) | DropReuse (_, _, next) | FreeReuse (_, next)
  | ShadowPush (_, _, _, next) | ShadowPop (_, _, next) -> has_self_recur self_id next
  | LetJoin (_, rhs, next) -> has_self_recur self_id rhs || has_self_recur self_id next
  | If (_, y, n) -> has_self_recur self_id y || has_self_recur self_id n
  | Switch (_, { consts; blocks; fail; _ }) ->
      List.exists (fun (_, e) -> has_self_recur self_id e) consts
      || List.exists (fun (_, e) -> has_self_recur self_id e) blocks
      || Option.fold ~none:false ~some:(has_self_recur self_id) fail
  | StaticCatch (b, _, _, h, _) -> has_self_recur self_id b || has_self_recur self_id h
  | CheckExn (_, e, next) -> has_self_recur self_id e || has_self_recur self_id next
  | _ -> false

let fresh_label ctx prefix =
  let n = !(ctx.next_label) in
  incr ctx.next_label;
  Printf.sprintf "%s_%d" prefix n

let rec emit_body out ctx handlers indent destination code =
  let line fmt = Buffer.add_string out (String.make indent ' '); Printf.bprintf out fmt in
  let rest = emit_body out ctx handlers indent destination in
  let atom = atom ctx in
  let computation c = computation ctx c in
  let emit_switch_cases scrut_expr arms default_fn =
    line "switch (%s) {\n" scrut_expr;
    List.iter (fun (tag, arm) ->
      line "case %d: {\n" tag;
      emit_body out ctx handlers (indent + 4) destination arm;
      if destination <> Return then line "    break;\n";
      line "}\n") arms;
    line "default: {\n";
    default_fn ();
    if destination <> Return then line "    break;\n";
    line "}\n";
    line "}\n"
  in
  match (code : Anf.aexpr) with
  | Halt value ->
      (match destination with
      | Return -> line "return %s;\n" (atom value)
      | Assign id -> line "%s = %s;\n" (name id) (atom value))
  | Let (_, PollFinalizers, next)
  | Let (_, ImportDependency _, next)
  | CheckExn (_, _, next)
  | ShadowPush (_, _, _, next)
  | ShadowPop (_, _, next) ->
      (* The embedded profile has no finalizer registry, fibers, or exceptions; traps replace raises. *)
      rest next
  | Let (g, GetGlobal mod_name, next) ->
      let ctx' = { ctx with global_mods = Ident.Map.add g mod_name ctx.global_mods } in
      emit_body out ctx' handlers indent destination next
  | Let (id, Field (slot, _, Var g), next) when Ident.Map.mem g ctx.global_mods ->
      let mod_name = Ident.Map.find g ctx.global_mods in
      (match Hashtbl.find_opt ctx.imported_slots (mod_name, slot) with
      | Some (sym, 0) ->
          record_extern ctx sym 0;
          line "ocamlcc_embedded_value %s = %s();\n" (name id) sym;
          rest next
      | Some (sym, arity) ->
          let ctx' = { ctx with imported_fns = Ident.Map.add id (sym, arity) ctx.imported_fns } in
          emit_body out ctx' handlers indent destination next
      | None -> unsupported "imported module slot")
  | Let (_, Recur (self_opt, args), _) ->
      let matches_self = match self_opt with
        | None -> true
        | Some target -> Ident.same target ctx.self_id
      in
      (match ctx.self_params with
      | Some params when matches_self && List.length params = List.length args && destination = Return ->
          let temps = List.mapi (fun i arg ->
            let tmp = fresh_label ctx ("tail_" ^ string_of_int i) in
            line "ocamlcc_embedded_value %s = %s;\n" tmp (atom arg);
            tmp) args in
          List.iter2 (fun p tmp -> line "%s = %s;\n" (name p) tmp) params temps;
          line "continue;\n"
      | _ -> unsupported "non-tail or mismatched self-recursion")
  | Let (res, App (Var target, args), tail)
    when Ident.same target ctx.self_id && is_tail_return res tail && destination = Return ->
      (match ctx.self_params with
      | Some params when List.length params = List.length args ->
          let temps = List.mapi (fun i arg ->
            let tmp = fresh_label ctx ("tail_" ^ string_of_int i) in
            line "ocamlcc_embedded_value %s = %s;\n" tmp (atom arg);
            tmp) args in
          List.iter2 (fun p tmp -> line "%s = %s;\n" (name p) tmp) params temps;
          line "continue;\n"
      | _ -> unsupported "non-tail or mismatched self-recursion")
  | Let (res, Assign (id, v), next) ->
      let tmp = fresh_label ctx "assign" in
      line "ocamlcc_embedded_value %s = %s;\n" tmp (atom v);
      line "ocamlcc_embedded_release(%s);\n" (name id);
      line "%s = %s;\n" (name id) tmp;
      line "ocamlcc_embedded_value %s = OCAMLCC_EMBEDDED_CONST_INT(0);\n" (name res);
      line "(void)%s;\n" (name res);
      rest next
  | Let (res, AssignImm (id, v), next) ->
      line "%s = %s;\n" (name id) (atom v);
      line "ocamlcc_embedded_value %s = OCAMLCC_EMBEDDED_CONST_INT(0);\n" (name res);
      line "(void)%s;\n" (name res);
      rest next
  | Let (id, Fun fn, next) ->
      if fn.loop_scalars <> [] then unsupported "scalar loop in closure";
      let arity = List.length fn.params in
      if arity = 0 then unsupported "zero-arity closure";
      let bound =
        List.fold_left (fun s (p, _) -> Ident.Set.add p s) Ident.Set.empty fn.params
      in
      let bound =
        match fn.closure_owner with
        | Some o -> Ident.Set.add o bound
        | None -> bound
      in
      let captures =
        Anf.free_vars fn.body
        |> Ident.Set.filter (fun v ->
             not (Ident.Set.mem v bound)
             && not (Ident.Map.mem v ctx.all_arities)
             && not (Ident.Map.mem v ctx.pool.values)
             && not (Ident.Map.mem v ctx.global_mods)
             && not (Ident.Map.mem v ctx.imported_fns))
        |> Ident.Set.elements
        |> List.sort (fun a b -> String.compare (Ident.unique_name a) (Ident.unique_name b))
      in
      let cid = !(ctx.next_closure) in
      incr ctx.next_closure;
      let thunk = Printf.sprintf "c_lam_%d" cid in
      Printf.bprintf ctx.extra_decls
        "static ocamlcc_embedded_value %s(ocamlcc_embedded_value c_clos, const ocamlcc_embedded_value *c_args);\n"
        thunk;
      Printf.bprintf ctx.extra_defs
        "\nstatic ocamlcc_embedded_value %s(ocamlcc_embedded_value c_clos, const ocamlcc_embedded_value *c_args)\n{\n"
        thunk;
      (match fn.closure_owner with
      | Some owner ->
          Printf.bprintf ctx.extra_defs "    ocamlcc_embedded_value %s = c_clos;\n" (name owner);
          Printf.bprintf ctx.extra_defs "    (void)%s;\n" (name owner)
      | None ->
          Buffer.add_string ctx.extra_defs "    ocamlcc_embedded_release(c_clos);\n");
      List.iteri (fun i cap ->
        Printf.bprintf ctx.extra_defs "    ocamlcc_embedded_value %s = ocamlcc_embedded_closure_env(c_clos, %d);\n"
          (name cap) i;
        Printf.bprintf ctx.extra_defs "    (void)%s;\n" (name cap)) captures;
      List.iteri (fun i (p, _) ->
        Printf.bprintf ctx.extra_defs "    ocamlcc_embedded_value %s = c_args[%d];\n" (name p) i;
        Printf.bprintf ctx.extra_defs "    (void)%s;\n" (name p)) fn.params;
      let lam_ctx = {
        ctx with
        arities = ctx.all_arities;
        self_id = id;
        self_params = None;
      } in
      emit_body ctx.extra_defs lam_ctx [] 4 Return fn.body;
      Buffer.add_string ctx.extra_defs "}\n";
      (match captures with
      | [] ->
          let expr = emit_const_closure ctx thunk arity in
          line "ocamlcc_embedded_value %s = %s;\n" (name id) expr
      | _ ->
          let n_cap = List.length captures in
          note_fields ctx (2 + n_cap);
          let cap_args = String.concat ", " (List.map (fun v -> atom (Anf.Var v)) captures) in
          line "ocamlcc_embedded_value %s = ocamlcc_embedded_closure(%s, %d, %d, (const ocamlcc_embedded_value[]){%s});\n"
            (name id) thunk arity n_cap cap_args);
      line "(void)%s;\n" (name id);
      rest next
  | Let (id, rhs, next) ->
      line "ocamlcc_embedded_value %s = %s;\n" (name id) (computation rhs);
      line "(void)%s;\n" (name id);
      rest next
  | MutLet (id, rhs, next) ->
      line "ocamlcc_embedded_value %s = %s;\n" (name id) (computation rhs);
      line "(void)%s;\n" (name id);
      rest next
  | LetJoin (id, rhs, next) ->
      line "ocamlcc_embedded_value %s;\n" (name id);
      emit_body out ctx handlers indent (Assign id) rhs;
      line "(void)%s;\n" (name id);
      rest next
  | While (cond, body) ->
      let c_var = Ident.create_local (fresh_label ctx "wcond") in
      let u_var = Ident.create_local (fresh_label ctx "wbody") in
      line "for (;;) {\n";
      line "    ocamlcc_embedded_value %s;\n" (name c_var);
      emit_body out ctx handlers (indent + 4) (Assign c_var) cond;
      line "    if (%s == OCAMLCC_EMBEDDED_CONST_INT(0)) break;\n" (name c_var);
      line "    ocamlcc_embedded_value %s;\n" (name u_var);
      emit_body out ctx handlers (indent + 4) (Assign u_var) body;
      line "    (void)%s;\n" (name u_var);
      line "}\n";
      (match destination with
      | Return -> line "return OCAMLCC_EMBEDDED_CONST_INT(0);\n"
      | Assign id -> line "%s = OCAMLCC_EMBEDDED_CONST_INT(0);\n" (name id))
  | For (var, start, stop, dir, body) ->
      let s_lbl = fresh_label ctx "for_s" in
      let e_lbl = fresh_label ctx "for_e" in
      let i_lbl = fresh_label ctx "for_i" in
      let u_var = Ident.create_local (fresh_label ctx "fbody") in
      let cmp, step =
        match dir with
        | Asttypes.Upto -> "<=", "++" ^ i_lbl
        | Asttypes.Downto -> ">=", "--" ^ i_lbl
      in
      line "{\n";
      line "    int32_t %s = ocamlcc_embedded_to_int(%s);\n" s_lbl (atom start);
      line "    int32_t %s = ocamlcc_embedded_to_int(%s);\n" e_lbl (atom stop);
      line "    if (%s %s %s) {\n" s_lbl cmp e_lbl;
      line "        for (int32_t %s = %s; ; %s) {\n" i_lbl s_lbl step;
      line "            ocamlcc_embedded_value %s = ocamlcc_embedded_int((uint32_t)%s);\n" (name var) i_lbl;
      line "            (void)%s;\n" (name var);
      line "            ocamlcc_embedded_value %s;\n" (name u_var);
      emit_body out ctx handlers (indent + 12) (Assign u_var) body;
      line "            (void)%s;\n" (name u_var);
      line "            if (%s == %s) break;\n" i_lbl e_lbl;
      line "        }\n";
      line "    }\n";
      line "}\n";
      (match destination with
      | Return -> line "return OCAMLCC_EMBEDDED_CONST_INT(0);\n"
      | Assign id -> line "%s = OCAMLCC_EMBEDDED_CONST_INT(0);\n" (name id))
  | If (condition, yes, no) ->
      let branch = emit_body out ctx handlers (indent + 4) destination in
      line "if (%s != ocamlcc_embedded_int(0)) {\n" (atom condition);
      branch yes;
      line "} else {\n";
      branch no;
      line "}\n"
  | Switch (scrut, { result_rep = None; consts; blocks; fail }) ->
      let scrut_v = fresh_label ctx "sw_scrut" in
      line "ocamlcc_embedded_value %s = %s;\n" scrut_v (atom scrut);
      (match consts, blocks with
      | [], [] ->
          (match fail with
          | Some f -> rest f
          | None -> line "__builtin_trap();\n")
      | _, [] ->
          emit_switch_cases
            (Printf.sprintf "ocamlcc_embedded_to_int(%s)" scrut_v)
            consts
            (fun () ->
              match fail with
              | Some f -> emit_body out ctx handlers (indent + 4) destination f
              | None -> line "    __builtin_trap();\n")
      | [], _ ->
          emit_switch_cases
            (Printf.sprintf "ocamlcc_embedded_tag(%s)" scrut_v)
            blocks
            (fun () ->
              match fail with
              | Some f -> emit_body out ctx handlers (indent + 4) destination f
              | None -> line "    __builtin_trap();\n")
      | _, _ ->
          (match fail with
          | None ->
              line "if ((%s & 1u) != 0) {\n" scrut_v;
              emit_body_switch_inner out ctx handlers (indent + 4) destination
                (Printf.sprintf "ocamlcc_embedded_to_int(%s)" scrut_v) consts
                (fun () -> Buffer.add_string out (String.make (indent + 8) ' ');
                           Buffer.add_string out "__builtin_trap();\n");
              line "} else {\n";
              emit_body_switch_inner out ctx handlers (indent + 4) destination
                (Printf.sprintf "ocamlcc_embedded_tag(%s)" scrut_v) blocks
                (fun () -> Buffer.add_string out (String.make (indent + 8) ' ');
                           Buffer.add_string out "__builtin_trap();\n");
              line "}\n"
          | Some f ->
              let fail_lbl = fresh_label ctx "sw_fail" in
              let done_lbl =
                match destination with
                | Return -> None
                | Assign _ -> Some (fresh_label ctx "sw_done")
              in
              let goto_fail () =
                Buffer.add_string out (String.make (indent + 8) ' ');
                Printf.bprintf out "goto %s;\n" fail_lbl
              in
              line "if ((%s & 1u) != 0) {\n" scrut_v;
              emit_body_switch_inner out ctx handlers (indent + 4) destination
                (Printf.sprintf "ocamlcc_embedded_to_int(%s)" scrut_v) consts goto_fail;
              line "} else {\n";
              emit_body_switch_inner out ctx handlers (indent + 4) destination
                (Printf.sprintf "ocamlcc_embedded_tag(%s)" scrut_v) blocks goto_fail;
              line "}\n";
              Option.iter (fun lbl -> line "goto %s;\n" lbl) done_lbl;
              line "%s: {\n" fail_lbl;
              emit_body out ctx handlers (indent + 4) destination f;
              line "}\n";
              Option.iter (fun lbl -> line "%s: ;\n" lbl) done_lbl))
  | StaticCatch (body, handler_id, params, handler, None) ->
      List.iter (fun p ->
        line "ocamlcc_embedded_value %s = ocamlcc_embedded_int(0);\n" (name p)) params;
      let sc_lbl = fresh_label ctx ("sc_" ^ string_of_int handler_id) in
      let done_lbl =
        match destination with
        | Return -> None
        | Assign _ -> Some (fresh_label ctx "sc_done")
      in
      let handlers' = (handler_id, (sc_lbl, params)) :: handlers in
      emit_body out ctx handlers' indent destination body;
      Option.iter (fun lbl -> line "goto %s;\n" lbl) done_lbl;
      line "%s: {\n" sc_lbl;
      emit_body out ctx handlers (indent + 4) destination handler;
      line "}\n";
      Option.iter (fun lbl -> line "%s: ;\n" lbl) done_lbl
  | StaticRaise (handler_id, args) ->
      (match List.assoc_opt handler_id handlers with
      | None -> unsupported "unbound static raise"
      | Some (sc_lbl, params) ->
          if List.length params <> List.length args then
            unsupported "static raise arity mismatch";
          let temps = List.mapi (fun i arg ->
            let tmp = fresh_label ctx ("sr_" ^ string_of_int i) in
            line "ocamlcc_embedded_value %s = %s;\n" tmp (atom arg);
            tmp) args in
          List.iter2 (fun p tmp -> line "%s = %s;\n" (name p) tmp) params temps;
          line "goto %s;\n" sc_lbl)
  | Retain (id, next) ->
      if not (Ident.Map.mem id ctx.pool.values
              || Ident.Map.mem id ctx.all_arities
              || Ident.Map.mem id ctx.global_mods
              || Ident.Map.mem id ctx.imported_fns) then
        line "ocamlcc_embedded_retain(%s);\n" (name id);
      rest next
  | Release (id, next) ->
      if not (Ident.Map.mem id ctx.pool.values
              || Ident.Map.mem id ctx.all_arities
              || Ident.Map.mem id ctx.global_mods
              || Ident.Map.mem id ctx.imported_fns) then
        line "ocamlcc_embedded_release(%s);\n" (name id);
      rest next
  | ReleaseMut (id, next) ->
      line "ocamlcc_embedded_release(%s);\n" (name id);
      rest next
  | DropReuse (v, tok, next) ->
      if Ident.Map.mem v ctx.pool.values then
        line "ocamlcc_embedded_value %s = 0;\n" (name tok)
      else
        line "ocamlcc_embedded_value %s = ocamlcc_embedded_drop_reuse(%s);\n" (name tok) (name v);
      rest next
  | FreeReuse (tok, next) ->
      line "ocamlcc_embedded_free_reuse(%s);\n" (name tok);
      rest next
  | _ -> unsupported "control flow or ARC operation"

and emit_body_switch_inner out ctx handlers indent destination scrut_expr arms default_fn =
  let line fmt = Buffer.add_string out (String.make indent ' '); Printf.bprintf out fmt in
  line "switch (%s) {\n" scrut_expr;
  List.iter (fun (tag, arm) ->
    line "case %d: {\n" tag;
    emit_body out ctx handlers (indent + 4) destination arm;
    if destination <> Return then line "    break;\n";
    line "}\n") arms;
  line "default: {\n";
  default_fn ();
  if destination <> Return then line "    break;\n";
  line "}\n";
  line "}\n"

let const_list_opt pool atoms =
  let rec loop acc = function
    | [] -> Some (List.rev acc)
    | a :: rest ->
        match const_atom_opt pool a with
        | Some expr -> loop (expr :: acc) rest
        | None -> None
  in
  loop [] atoms

let functions pool code =
  let check_fn known (fn : Anf.lfunction) =
    if Option.is_some fn.closure_owner || fn.loop_scalars <> [] then
      unsupported "closure or scalar loop";
    let parameters = List.map fst fn.params in
    let inputs = List.fold_left (fun ids id -> Ident.Set.add id ids) known parameters in
    if not (Ident.Set.subset (Anf.free_vars fn.body) inputs) then
      unsupported "capturing closure"
  in
  let rec is_module_halt block : Anf.aexpr -> bool = function
    | Halt (Var result) -> Ident.same block result
    | Retain (id, next) | Release (id, next) when Ident.Map.mem id pool.values ->
        is_module_halt block next
    | CheckExn (_, _, next) | Let (_, PollFinalizers, next) ->
        is_module_halt block next
    | _ -> false
  in
  let is_export_atom known = function
    | Anf.Var id | Anf.ModuleSlot (id, _) -> Ident.Set.mem id known
    | a -> Option.is_some (const_atom_opt pool a)
  in
  let rec collect definitions aliases known : Anf.aexpr -> _ = function
    | Let (id, Fun fn, next) ->
        check_fn known fn;
        collect ((id, fn) :: definitions) aliases (Ident.Set.add id known) next
    | LetRec (bindings, next) ->
        let known' = List.fold_left (fun acc (rb : Anf.rec_binding) ->
          Ident.Set.add rb.id acc) known bindings in
        let defs' = List.fold_left (fun acc (rb : Anf.rec_binding) ->
          check_fn known' rb.def;
          (rb.id, rb.def) :: acc) definitions bindings in
        collect defs' aliases known' next
    | Let (block, MakeBlock (0, _, exports), tail)
      when is_module_halt block tail &&
           List.for_all (is_export_atom known) exports ->
        let resolve id =
          match Ident.Map.find_opt id aliases with Some orig -> orig | None -> id
        in
        let seen = ref Ident.Set.empty in
        let const_exports =
          List.filter_map (function
            | Anf.Var id | Anf.ModuleSlot (id, _) when Ident.Map.mem id pool.values ->
                let orig = resolve id in
                if Ident.Set.mem orig !seen then None
                else (seen := Ident.Set.add orig !seen; Some orig)
            | _ -> None) exports
        in
        (List.rev definitions, const_exports)
    | Let (id, Atom a, next) ->
        (match const_atom_opt pool a with
        | Some expr ->
            let aliases' =
              match a with
              | Var orig | ModuleSlot (orig, _) ->
                  let root = match Ident.Map.find_opt orig aliases with Some r -> r | None -> orig in
                  Ident.Map.add id root aliases
              | _ -> aliases
            in
            pool.values <- Ident.Map.add id expr pool.values;
            collect definitions aliases' (Ident.Set.add id known) next
        | None -> unsupported "module initializer")
    | Let (id, MakeBlock (tag, _, fields), next) when tag >= 0 && tag <= 255 ->
        (match const_list_opt pool fields with
        | Some exprs ->
            let expr = emit_const_block pool tag exprs in
            pool.values <- Ident.Map.add id expr pool.values;
            collect definitions aliases (Ident.Set.add id known) next
        | None -> unsupported "module initializer")
    | Let (id, MakeArray (_, elems), next) ->
        (match const_list_opt pool elems with
        | Some exprs ->
            let expr = emit_const_block pool 0 exprs in
            pool.values <- Ident.Map.add id expr pool.values;
            collect definitions aliases (Ident.Set.add id known) next
        | None -> unsupported "module initializer")
    | Let (_, StoreModuleSlot (id, _), next) when Ident.Set.mem id known ->
        collect definitions aliases known next
    | Retain (id, next) | Release (id, next) when Ident.Set.mem id known ->
        collect definitions aliases known next
    | Let (_, ImportDependency _, next)
    | CheckExn (_, _, next) | Let (_, PollFinalizers, next) ->
        collect definitions aliases known next
    | _ -> unsupported "module initializer"
  in
  collect [] Ident.Map.empty Ident.Set.empty code

let reachable roots definitions =
  let rec expand needed =
    let needed' = List.fold_left (fun acc (id, (fn : Anf.lfunction)) ->
      if Ident.Set.mem id acc then Ident.Set.union acc (Anf.free_vars fn.body) else acc)
      needed definitions in
    if Ident.Set.equal needed needed' then needed else expand needed'
  in
  let needed = expand roots in
  List.filter (fun (id, _) -> Ident.Set.mem id needed) definitions

let parameters names =
  match names with
  | [] -> "void"
  | _ -> String.concat ", " (List.map (fun name -> "ocamlcc_embedded_value " ^ name) names)

let emit ?(cmis = []) ~modname ~exported (program : Anf.program) =
  try
    let roots = List.fold_left (fun roots (_, id) -> Ident.Set.add id roots)
        Ident.Set.empty exported in
    let pool = create_const_pool () in
    let imported_slots = load_imported_slots cmis in
    let extern_decls = Hashtbl.create 16 in
    let max_fields = ref 0 in
    let extra_decls = Buffer.create 256 in
    let extra_consts = Buffer.create 256 in
    let extra_defs = Buffer.create 512 in
    let top_closures = Hashtbl.create 16 in
    let imported_closures = Hashtbl.create 16 in
    let next_closure = ref 0 in
    let all_functions, const_exports = functions pool program.code in
    if Ident.Set.is_empty roots && const_exports = [] then
      unsupported "unit with no exported functions";
    let functions = reachable roots all_functions in
    let arities = List.fold_left (fun map (id, (fn : Anf.lfunction)) ->
        Ident.Map.add id (List.length fn.params) map) Ident.Map.empty functions in
    if not (Ident.Set.for_all (fun id -> Ident.Map.mem id arities || Ident.Map.mem id pool.values) roots) then
      unsupported "non-function export";
    let header = Buffer.create 512 in
    let decls = Buffer.create 512 in
    let bodies = Buffer.create 2048 in
    let guard = prefix modname ^ "_h" in
    Printf.bprintf header "#ifndef %s\n#define %s\n\n" guard guard;
    Buffer.add_string header
      "#include \"ocamlcc_embedded.h\"\n\n#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n\
       /* Function arguments and results use tagged values. Calls consume owned arguments. */\n";
    List.iter (fun (id, (fn : Anf.lfunction)) ->
      let names = List.map (fun (p, _) -> name p) fn.params in
      Printf.bprintf decls "static ocamlcc_embedded_value %s(%s);\n"
        (name id) (parameters names)) functions;
    List.iter (fun (id, (fn : Anf.lfunction)) ->
      let param_ids = List.map fst fn.params in
      let names = List.map name param_ids in
      Printf.bprintf bodies "\nstatic ocamlcc_embedded_value %s(%s)\n{\n"
        (name id) (parameters names);
      List.iter (fun p -> Printf.bprintf bodies "    (void)%s;\n" p) names;
      let is_loop = has_self_recur id fn.body in
      (* Exclude self from arities so non-tail self-recursion is rejected. *)
      let body_arities = Ident.Map.remove id arities in
      let ctx = {
        pool;
        arities = body_arities;
        all_arities = arities;
        imported_slots;
        extern_decls;
        global_mods = Ident.Map.empty;
        imported_fns = Ident.Map.empty;
        max_fields;
        extra_decls;
        extra_consts;
        extra_defs;
        top_closures;
        imported_closures;
        next_closure;
        self_id = id;
        self_params = if is_loop then Some param_ids else None;
        next_label = ref 0;
      } in
      if is_loop then begin
        Buffer.add_string bodies "    for (;;) {\n";
        emit_body bodies ctx [] 8 Return fn.body;
        Buffer.add_string bodies "    }\n"
      end else
        emit_body bodies ctx [] 4 Return fn.body;
      Buffer.add_string bodies "}\n";
      if Ident.Set.mem id roots then begin
        let symbol = exported_name modname id in
        let names = List.mapi (fun i _ -> "arg" ^ string_of_int i) names in
        Printf.bprintf header "ocamlcc_embedded_value %s(%s);\n" symbol (parameters names);
        Printf.bprintf bodies "\nocamlcc_embedded_value %s(%s)\n{\n    return %s(%s);\n}\n"
          symbol (parameters names) (name id) (String.concat ", " names)
      end) functions;
    (* Exported top-level constants as zero-argument getters returning flash pointers/immediates. *)
    List.iter (fun id ->
      match Ident.Map.find_opt id pool.values with
      | Some expr when not (Ident.Map.mem id arities) ->
          let symbol = exported_name modname id in
          Printf.bprintf header "ocamlcc_embedded_value %s(void);\n" symbol;
          Printf.bprintf bodies "\nocamlcc_embedded_value %s(void)\n{\n    return %s;\n}\n"
            symbol expr
      | _ -> ()) const_exports;
    let source = Buffer.create (Buffer.length decls + Buffer.length bodies + 512) in
    Buffer.add_string source "#include \"ocamlcc_embedded.h\"\n";
    if !max_fields > 0 then
      Printf.bprintf source
        "_Static_assert(OCAMLCC_EMBEDDED_MAX_FIELDS >= %d,\n\
        \               \"OCAMLCC_EMBEDDED_MAX_FIELDS is too small for this module\");\n"
        !max_fields;
    let sorted_externs =
      Hashtbl.fold (fun sym arity acc -> (sym, arity) :: acc) extern_decls []
      |> List.sort (fun (a, _) (b, _) -> String.compare a b)
    in
    List.iter (fun (sym, arity) ->
      let params = List.init arity (fun i -> "arg" ^ string_of_int i) in
      Printf.bprintf source "extern ocamlcc_embedded_value %s(%s);\n"
        sym (parameters params)) sorted_externs;
    List.iter (Buffer.add_string source) (List.rev pool.defs);
    Buffer.add_buffer source decls;
    Buffer.add_buffer source extra_decls;
    Buffer.add_buffer source extra_consts;
    Buffer.add_buffer source extra_defs;
    Buffer.add_buffer source bodies;
    Buffer.add_string header "\n#ifdef __cplusplus\n}\n#endif\n\n#endif\n";
    Ok { source = Buffer.contents source; header = Buffer.contents header }
  with Unsupported feature -> Error ("embedded C does not support " ^ feature)
