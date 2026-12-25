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
let exported_symbol modname val_name = prefix modname ^ "_" ^ fragment val_name
let exported_name modname id = exported_symbol modname (Ident.name id)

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
    Frontend.iter_signature_slots (fun item slot -> match item, slot with
      | Types.Sig_value (id, vd, _), Some slot ->
          let sym = exported_symbol mod_name (Ident.name id) in
          Hashtbl.replace tbl (mod_name, slot) (sym, arrow_arity vd.Types.val_type)
      | _ -> ()) cmi.Cmi_format.cmi_sign) cmis;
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
  let declaration, fields =
    match field_exprs with
    | [] -> "", ""
    | _ ->
        Printf.sprintf "    ocamlcc_embedded_value fields[%d];\n" len,
        ",\n    { " ^ String.concat ", " field_exprs ^ " }"
  in
  let def = Printf.sprintf
    "\nstatic const struct {\n\
    \    struct ocamlcc_embedded_header hdr;\n\
     %s} %s = {\n\
    \    { OCAMLCC_EMBEDDED_REFS_IMMORTAL, %d, OCAMLCC_EMBEDDED_FLAG_FIELDS, %d, 0xffffu }%s\n\
     };\n"
    declaration sym tag len fields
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

let const_atom_opt pool (atom : Anf.atom) =
  match atom with
  | Unit -> Some "OCAMLCC_EMBEDDED_CONST_INT(0)"
  | Var id | ModuleSlot (id, _) -> Ident.Map.find_opt id pool.values
  | _ ->
      match Anf.constant_of_atom atom with
      | Some ((C_int _ | C_char _ | C_string _ | C_block _) as constant) ->
          Some (const_item pool constant)
      | _ -> None

type destination = Return | Assign of Ident.t

module Forwarder = struct
  type t = Local of Ident.t | Imported of string
end

type emit_ctx = {
  pool : const_pool;
  arities : int Ident.Map.t;
  all_arities : int Ident.Map.t;
  imported_slots : (string * int, string * int) Hashtbl.t;
  extern_decls : (string, int) Hashtbl.t;
  global_mods : string Ident.Map.t;
  loans : Ident.Set.t;
  imported_fns : (string * int) Ident.Map.t;
  max_fields : int ref;
  extra_decls : Buffer.t;
  extra_consts : Buffer.t;
  extra_defs : Buffer.t;
  forwarders : (Forwarder.t, string) Hashtbl.t;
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

let forwarding_closure ctx ~thunk ~callee arity =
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
    thunk callee (String.concat ", " args);
  emit_const_closure ctx thunk arity

let ensure_forwarder ctx (target : Forwarder.t) arity =
  Sys_util.memoized ctx.forwarders target (fun () ->
      let thunk, callee = match target with
        | Local id -> let callee = name id in "t_" ^ callee, callee
        | Imported sym ->
            record_extern ctx sym arity;
            let cid = !(ctx.next_closure) in
            incr ctx.next_closure;
            Printf.sprintf "t_imp_%d" cid, sym
      in
      forwarding_closure ctx ~thunk ~callee arity)

let imported_slot ?(feature = "imported module slot") ctx global slot =
  let mod_name = Ident.Map.find global ctx.global_mods in
  match Hashtbl.find_opt ctx.imported_slots (mod_name, slot) with
  | Some binding -> binding
  | None -> unsupported feature

let static_binding ctx id =
  Ident.Map.mem id ctx.pool.values || Ident.Map.mem id ctx.all_arities
  || Ident.Map.mem id ctx.global_mods || Ident.Map.mem id ctx.imported_fns

let rec atom ctx : Anf.atom -> string = function
  | (Var id | ModuleSlot (id, _)) as value ->
      (match Ident.Map.find_opt id ctx.pool.values with
      | Some expr -> expr
      | None ->
          match Ident.Map.find_opt id ctx.all_arities with
          | Some arity -> ensure_forwarder ctx (Local id) arity
          | None ->
              match value, Ident.Map.find_opt id ctx.imported_fns with
              | Var _, Some (sym, arity) -> ensure_forwarder ctx (Imported sym) arity
              | Var _, None -> name id
              | _ -> unsupported "module slot")
  | MutVar id -> name id
  | BorrowedField (slot, Var g) when Ident.Map.mem g ctx.global_mods ->
      (match imported_slot ctx g slot with
      | sym, 0 ->
          record_extern ctx sym 0;
          Printf.sprintf "%s()" sym
      | sym, arity -> ensure_forwarder ctx (Imported sym) arity)
  | BorrowedField (slot, owner) ->
      Printf.sprintf "ocamlcc_embedded_field(%s, %d)" (atom ctx owner) slot
  | atom ->
      match const_atom_opt ctx.pool atom with
      | Some value -> value
      | None -> unsupported "value"

let comparison : Lambda.integer_comparison -> string = function
  | Ceq -> "==" | Cne -> "!=" | Clt -> "<" | Cgt -> ">" | Cle -> "<=" | Cge -> ">="

let binary_operator : Anf.binop -> string = function
  | Add -> "add" | Sub -> "sub" | Mul -> "mul" | Div -> "div" | Mod -> "mod"
  | And -> "and" | Or -> "or" | Xor -> "xor" | Lsl -> "lsl" | Lsr -> "lsr"
  | Asr -> "asr" | Compare_ints -> "compare_ints" | Isout -> "isout"
  | _ -> unsupported "computation"

let computation ctx : Anf.cexpr -> string =
  let atom = atom ctx in
  let runtime_call fn args = "ocamlcc_embedded_" ^ fn ^ "(" ^ String.concat ", " args ^ ")" in
  let field_args fields =
    let count = List.length fields in
    let values = match fields with
      | [] -> "0"
      | _ -> "(const ocamlcc_embedded_value[]){" ^ String.concat ", " (List.map atom fields) ^ "}"
    in
    [string_of_int count; values]
  in
  let block_call fn extra tag fields =
    note_fields ctx (List.length fields);
    let fn, extra = match tag with
      | None -> fn, extra
      | Some tag -> fn ^ "_tagged", extra @ [string_of_int tag]
    in
    runtime_call fn (extra @ field_args fields)
  in
  let named_call sym args =
    Printf.sprintf "%s(%s)" sym (String.concat ", " (List.map atom args))
  in
  let imported_call (sym, arity) args =
    if List.length args = arity then begin
      record_extern ctx sym arity;
      named_call sym args
    end else
      let closure = ensure_forwarder ctx (Imported sym) arity in
      runtime_call "apply" (closure :: field_args args)
  in
  let offset op k a =
    if k < -1073741824 || k > 1073741823 then
      unsupported "integer offset outside the signed 31-bit range";
    runtime_call op [atom a; Printf.sprintf "INT32_C(%d)" k]
  in
  function
  | Atom value -> atom value
  | Binop (Cmp op, a, b) ->
      Printf.sprintf "ocamlcc_embedded_int(ocamlcc_embedded_to_int(%s) %s ocamlcc_embedded_to_int(%s))"
        (atom a) (comparison op) (atom b)
  | Binop (op, a, b) -> runtime_call (binary_operator op) [atom a; atom b]
  | Unop (Offset k, a) -> offset "offset" k a
  | OffsetRef (k, r) -> offset "offset_ref" k r
  | Unop (op, a) ->
      let op = match op with
        | Neg -> "neg" | Not -> "not" | Isint -> "isint"
        | String_length -> "string_length" | Array_length -> "array_length"
        | _ -> unsupported "computation"
      in
      runtime_call op [atom a]
  | StringGet (checked, s, i) -> runtime_call "string_get" [atom s; atom i; string_of_bool checked]
  | ArrayGet (checked, _, a, i) -> runtime_call "array_get" [atom a; atom i; string_of_bool checked]
  | IntSelect (op, a, b) ->
      let cmp = match op with Builtins.Min -> "<=" | Max -> ">=" in
      Printf.sprintf "(ocamlcc_embedded_to_int(%s) %s ocamlcc_embedded_to_int(%s) ? %s : %s)"
        (atom a) cmp (atom b) (atom a) (atom b)
  | Field (slot, kind, owner) ->
      let load = match kind with
        | Anf.Immediate_field | Loaned_field -> "ocamlcc_embedded_field"
        | _ -> "ocamlcc_embedded_field_owned"
      in
      Printf.sprintf "%s(%s, %d)" load (atom owner) slot
  | SetField (slot, _, owner, v) ->
      Printf.sprintf "ocamlcc_embedded_set_field(%s, %d, %s)" (atom owner) slot (atom v)
  | ArraySet (checked, _, arr, idx, v) ->
      runtime_call "array_set" [atom arr; atom idx; atom v; string_of_bool checked]
  | CreateBytes len -> runtime_call "bytes_create" [atom len]
  | BytesSet (checked, b, idx, ch) ->
      runtime_call "bytes_set" [atom b; atom idx; atom ch; string_of_bool checked]
  | MakeArrayInit (len, init) -> runtime_call "array_make" [atom len; atom init]
  | MakeArray (_, fields) -> block_call "block" [] None fields
  | MakeBlock (tag, _, fields) when tag >= 0 && tag <= 255 ->
      let tag = if tag = 0 && fields <> [] then None else Some tag in
      block_call "block" [] tag fields
  | AllocReuse ({ primary; fallback }, tag, _, (_ :: _ as fields)) when tag >= 0 && tag <= 255 ->
      let fallback = Option.fold ~none:"0" ~some:name fallback in
      block_call "alloc_reuse" [name primary; fallback] (if tag = 0 then None else Some tag) fields
  | App (Var target, _) when Ident.same target ctx.self_id -> unsupported "computation"
  | App (Var id, args) when Ident.Map.find_opt id ctx.arities = Some (List.length args) ->
      named_call (name id) args
  | App (Var id, args) when Ident.Map.mem id ctx.imported_fns ->
      imported_call (Ident.Map.find id ctx.imported_fns) args
  | App (BorrowedField (slot, Var g), args) when Ident.Map.mem g ctx.global_mods ->
      imported_call (imported_slot ~feature:"imported module call" ctx g slot) args
  | App (callee, args) ->
      let closure = atom callee in
      runtime_call "apply" (closure :: field_args args)
  | NativeCcall ({ primitive = pd; _ }, args) ->
      let sym = if pd.Primitive.prim_native_name <> "" then pd.prim_native_name else pd.prim_name in
      if not (valid_c_ident sym) then
        unsupported ("external C symbol " ^ sym);
      if not (is_tagged_repr pd.prim_native_repr_res
              && List.for_all is_tagged_repr pd.prim_native_repr_args) then
        unsupported "unboxed external C ABI";
      record_extern ctx sym (List.length args);
      named_call sym args
  | LoopPollDue _ | KeepAlive _ ->
      "OCAMLCC_EMBEDDED_CONST_INT(0)"
  | ScalarApp _ | DirectScalarApp _ -> unsupported "scalar call"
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
  | LetRec _ | ScalarIf _ | StringSwitch _ | TryWith _ | While _ | For _ -> false
  | expr -> Anf.exists_child (has_self_recur self_id) expr

let fresh_label ctx prefix =
  let n = !(ctx.next_label) in
  incr ctx.next_label;
  Printf.sprintf "%s_%d" prefix n

let indented out indent fmt = Buffer.add_string out (String.make indent ' '); Printf.bprintf out fmt

let rec emit_body out ctx handlers indent destination code =
  let line fmt = indented out indent fmt in
  let rest = emit_body out ctx handlers indent destination in
  let atom = atom ctx in
  let result value =
    match destination with
    | Return -> line "return %s;\n" value
    | Assign id -> line "%s = %s;\n" (name id) value
  in
  let bind id value =
    line "ocamlcc_embedded_value %s = %s;\n" (name id) value;
    line "(void)%s;\n" (name id)
  in
  let assign_parameters prefix params args =
    let temps = List.mapi (fun i arg ->
      let tmp = fresh_label ctx (prefix ^ string_of_int i) in
      line "ocamlcc_embedded_value %s = %s;\n" tmp (atom arg);
      tmp) args in
    List.iter2 (fun p tmp -> line "%s = %s;\n" (name p) tmp) params temps
  in
  let recur args =
    match ctx.self_params with
    | Some params when destination = Return && List.length params = List.length args ->
        assign_parameters "tail_" params args;
        line "continue;\n"
    | _ -> unsupported "non-tail or mismatched self-recursion"
  in
  match (code : Anf.aexpr) with
  | Halt value -> result (atom value)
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
      (match imported_slot ctx g slot with
      | sym, 0 ->
          record_extern ctx sym 0;
          line "ocamlcc_embedded_value %s = %s();\n" (name id) sym;
          rest next
      | sym, arity ->
          let ctx' = { ctx with imported_fns = Ident.Map.add id (sym, arity) ctx.imported_fns } in
          emit_body out ctx' handlers indent destination next)
  | Let (_, Recur (self, args), _) ->
      if Option.fold ~none:true ~some:(Ident.same ctx.self_id) self then recur args
      else unsupported "non-tail or mismatched self-recursion"
  | Let (res, App (Var target, args), tail)
    when Ident.same target ctx.self_id && is_tail_return res tail && destination = Return ->
      recur args
  | Let (res, (Assign (id, v) | AssignImm (id, v) as rhs), next) ->
      let value = match rhs with
        | Assign _ ->
            let tmp = fresh_label ctx "assign" in
            line "ocamlcc_embedded_value %s = %s;\n" tmp (atom v);
            line "ocamlcc_embedded_release(%s);\n" (name id);
            tmp
        | _ -> atom v
      in
      line "%s = %s;\n" (name id) value;
      bind res "OCAMLCC_EMBEDDED_CONST_INT(0)";
      rest next
  | Let (id, Fun fn, next) ->
      if fn.loop_scalars <> [] || fn.scalar_params <> [] || Option.is_some fn.return_scalar then
        unsupported "scalar loop or signature in closure";
      let arity = List.length fn.params in
      if arity = 0 then unsupported "zero-arity closure";
      let captures =
        Anf.function_free_vars fn
        |> Ident.Set.filter (fun id -> not (static_binding ctx id))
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
  | Let (id, (Field (_, Loaned_field, _) as ce), next) ->
      (* This profile has one thread, so a loan never holds a reference. *)
      bind id (computation ctx ce);
      emit_body out { ctx with loans = Ident.Set.add id ctx.loans } handlers indent destination next
  | Let (id, rhs, next) | MutLet (id, rhs, next) ->
      bind id (computation ctx rhs);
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
      result "OCAMLCC_EMBEDDED_CONST_INT(0)"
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
      result "OCAMLCC_EMBEDDED_CONST_INT(0)"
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
      let switch at = emit_body_switch_inner out ctx handlers at destination in
      let emit_fail at () =
        match fail with
        | Some arm -> emit_body out ctx handlers at destination arm
        | None -> indented out at "__builtin_trap();\n"
      in
      let const_scrut = Printf.sprintf "ocamlcc_embedded_to_int(%s)" scrut_v in
      let block_scrut = Printf.sprintf "ocamlcc_embedded_tag(%s)" scrut_v in
      (match consts, blocks with
      | [], [] -> emit_fail indent ()
      | _, [] -> switch indent const_scrut consts (emit_fail (indent + 4))
      | [], _ -> switch indent block_scrut blocks (emit_fail (indent + 4))
      | _, _ ->
          let fail_label = Option.map (fun _ -> fresh_label ctx "sw_fail") fail in
          let done_label = match fail_label, destination with
            | Some _, Assign _ -> Some (fresh_label ctx "sw_done")
            | _ -> None
          in
          let default () = match fail_label with
            | None -> emit_fail (indent + 8) ()
            | Some label -> indented out (indent + 8) "goto %s;\n" label
          in
          line "if ((%s & 1u) != 0) {\n" scrut_v;
          switch (indent + 4) const_scrut consts default;
          line "} else {\n";
          switch (indent + 4) block_scrut blocks default;
          line "}\n";
          Option.iter (fun label -> line "goto %s;\n" label) done_label;
          Option.iter (fun label ->
            line "%s: {\n" label;
            emit_fail (indent + 4) ();
            line "}\n") fail_label;
          Option.iter (fun label -> line "%s: ;\n" label) done_label)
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
          assign_parameters "sr_" params args;
          line "goto %s;\n" sc_lbl)
  | Release (id, next) when Ident.Set.mem id ctx.loans -> rest next
  | (Retain (id, next) | Release (id, next)) as operation ->
      if not (static_binding ctx id) then begin
        let verb = match operation with Retain _ -> "retain" | _ -> "release" in
        line "ocamlcc_embedded_%s(%s);\n" verb (name id)
      end;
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
  let line fmt = indented out indent fmt in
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
    if Option.is_some fn.closure_owner || fn.loop_scalars <> []
       || fn.scalar_params <> [] || Option.is_some fn.return_scalar then
      unsupported "closure or scalar loop";
    if not (Ident.Set.subset (Anf.function_free_vars fn) known) then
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
    | Let (id, (MakeBlock (_, _, fields) | MakeArray (_, fields) as ce), next) ->
        let tag = match ce with MakeBlock (tag, _, _) -> tag | _ -> 0 in
        if tag < 0 || tag > 255 then unsupported "module initializer";
        (match const_list_opt pool fields with
        | Some exprs ->
            let expr = emit_const_block pool tag exprs in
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
  let needed = Anf.reachable_functions roots definitions in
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
    let forwarders = Hashtbl.create 16 in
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
    let emit_export id names result =
      let signature = Printf.sprintf "ocamlcc_embedded_value %s(%s)"
          (exported_name modname id) (parameters names) in
      Printf.bprintf header "%s;\n" signature;
      Printf.bprintf bodies "\n%s\n{\n    return %s;\n}\n" signature result
    in
    List.iter (fun (id, (fn : Anf.lfunction)) ->
      let param_ids = List.map fst fn.params in
      let names = List.map name param_ids in
      let signature = Printf.sprintf "static ocamlcc_embedded_value %s(%s)"
          (name id) (parameters names) in
      Printf.bprintf decls "%s;\n" signature;
      Printf.bprintf bodies "\n%s\n{\n" signature;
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
        loans = Ident.Set.empty;
        imported_fns = Ident.Map.empty;
        max_fields;
        extra_decls;
        extra_consts;
        extra_defs;
        forwarders;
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
        let names = List.mapi (fun i _ -> "arg" ^ string_of_int i) names in
        emit_export id names (Printf.sprintf "%s(%s)" (name id) (String.concat ", " names))
      end) functions;
    (* Exported top-level constants are zero-argument getters. *)
    List.iter (fun id ->
      match Ident.Map.find_opt id pool.values with
      | Some expr when not (Ident.Map.mem id arities) -> emit_export id [] expr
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
