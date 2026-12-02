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
let exported_name modname id = prefix modname ^ "_" ^ fragment (Ident.name id)

let rec atom : Anf.atom -> string = function
  | Var id -> name id
  | Unit -> "ocamlcc_embedded_int(0)"
  | Int n ->
      if n < -1073741824 || n > 1073741823 then
        unsupported "integer literal outside the signed 31-bit range";
      Printf.sprintf "ocamlcc_embedded_int(UINT32_C(0x%lx))" (Int32.of_int n)
  | BorrowedField (slot, owner) ->
      Printf.sprintf "ocamlcc_embedded_field(%s, %d)" (atom owner) slot
  | _ -> unsupported "value"

let comparison : Lambda.integer_comparison -> string = function
  | Ceq -> "==" | Cne -> "!=" | Clt -> "<" | Cgt -> ">" | Cle -> "<=" | Cge -> ">="

let computation arities : Anf.cexpr -> string = function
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
  | MakeBlock (tag, _, (_ :: _ as fields)) when tag >= 0 && tag <= 255 ->
      let args = String.concat ", " (List.map atom fields) in
      if tag = 0 then
        Printf.sprintf "ocamlcc_embedded_block(%d, (const ocamlcc_embedded_value[]){%s})"
          (List.length fields) args
      else
        Printf.sprintf "ocamlcc_embedded_block_tagged(%d, %d, (const ocamlcc_embedded_value[]){%s})"
          tag (List.length fields) args
  | AllocReuse ({ primary; fallback }, tag, _, (_ :: _ as fields)) when tag >= 0 && tag <= 255 ->
      let fallback_expr = match fallback with None -> "0" | Some id -> name id in
      let args = String.concat ", " (List.map atom fields) in
      if tag = 0 then
        Printf.sprintf "ocamlcc_embedded_alloc_reuse(%s, %s, %d, (const ocamlcc_embedded_value[]){%s})"
          (name primary) fallback_expr (List.length fields) args
      else
        Printf.sprintf
          "ocamlcc_embedded_alloc_reuse_tagged(%s, %s, %d, %d, (const ocamlcc_embedded_value[]){%s})"
          (name primary) fallback_expr tag (List.length fields) args
  | App (Var id, args) when Ident.Map.find_opt id arities = Some (List.length args) ->
      Printf.sprintf "%s(%s)" (name id) (String.concat ", " (List.map atom args))
  | _ -> unsupported "computation"

type destination = Return | Assign of Ident.t

type emit_ctx = {
  arities : int Ident.Map.t;
  self_id : Ident.t;
  self_params : Ident.t list option;
  next_label : int ref;
}

let rec is_tail_return res = function
  | Anf.Halt (Anf.Var v) -> Ident.same res v
  | Anf.CheckExn (_, _, next) | Anf.Let (_, Anf.PollFinalizers, next) ->
      is_tail_return res next
  | _ -> false

let rec has_self_recur self_id : Anf.aexpr -> bool = function
  | Let (_, Recur _, _) -> true
  | Let (res, App (Var target, _), tail)
    when Ident.same target self_id && is_tail_return res tail -> true
  | Let (_, _, next) | Retain (_, next) | Release (_, next)
  | DropReuse (_, _, next) | FreeReuse (_, next) -> has_self_recur self_id next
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
  | CheckExn (_, _, next) ->
      (* The embedded profile has no finalizer registry or exceptions; traps replace raises. *)
      rest next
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
  | Let (id, rhs, next) ->
      line "ocamlcc_embedded_value %s = %s;\n" (name id) (computation ctx.arities rhs);
      rest next
  | LetJoin (id, rhs, next) ->
      line "ocamlcc_embedded_value %s;\n" (name id);
      emit_body out ctx handlers indent (Assign id) rhs;
      rest next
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
  | Retain (id, next) -> line "ocamlcc_embedded_retain(%s);\n" (name id); rest next
  | Release (id, next) -> line "ocamlcc_embedded_release(%s);\n" (name id); rest next
  | DropReuse (v, tok, next) ->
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

let functions code =
  let check_fn known (fn : Anf.lfunction) =
    if Option.is_some fn.closure_owner || fn.loop_scalars <> [] then
      unsupported "closure or scalar loop";
    let parameters = List.map fst fn.params in
    let inputs = List.fold_left (fun ids id -> Ident.Set.add id ids) known parameters in
    if not (Ident.Set.subset (Anf.free_vars fn.body) inputs) then
      unsupported "capturing closure"
  in
  let rec collect definitions known : Anf.aexpr -> _ = function
    | Let (id, Fun fn, next) ->
        check_fn known fn;
        collect ((id, fn) :: definitions) (Ident.Set.add id known) next
    | LetRec (bindings, next) ->
        let known' = List.fold_left (fun acc (rb : Anf.rec_binding) ->
          Ident.Set.add rb.id acc) known bindings in
        let defs' = List.fold_left (fun acc (rb : Anf.rec_binding) ->
          check_fn known' rb.def;
          (rb.id, rb.def) :: acc) definitions bindings in
        collect defs' known' next
    | Let (block, MakeBlock (0, _, exports), Halt (Var result))
      when Ident.same block result &&
           List.for_all (function Anf.Var id -> Ident.Set.mem id known | _ -> false) exports ->
        List.rev definitions
    | _ -> unsupported "module initializer"
  in
  collect [] Ident.Set.empty code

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

let emit ~modname ~exported (program : Anf.program) =
  try
    let roots = List.fold_left (fun roots (_, id) -> Ident.Set.add id roots)
        Ident.Set.empty exported in
    if Ident.Set.is_empty roots then unsupported "unit with no exported functions";
    let functions = functions program.code |> reachable roots in
    let arities = List.fold_left (fun map (id, (fn : Anf.lfunction)) ->
        Ident.Map.add id (List.length fn.params) map) Ident.Map.empty functions in
    if not (Ident.Set.for_all (fun id -> Ident.Map.mem id arities) roots) then
      unsupported "non-function export";
    let source = Buffer.create 2048 and header = Buffer.create 512 in
    Buffer.add_string source "#include \"ocamlcc_embedded.h\"\n";
    let guard = prefix modname ^ "_h" in
    Printf.bprintf header "#ifndef %s\n#define %s\n\n" guard guard;
    Buffer.add_string header
      "#include \"ocamlcc_embedded.h\"\n\n#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n\
       /* Function arguments and results use tagged values. Calls consume owned arguments. */\n";
    List.iter (fun (id, (fn : Anf.lfunction)) ->
      let names = List.map (fun (p, _) -> name p) fn.params in
      Printf.bprintf source "static ocamlcc_embedded_value %s(%s);\n"
        (name id) (parameters names)) functions;
    List.iter (fun (id, (fn : Anf.lfunction)) ->
      let param_ids = List.map fst fn.params in
      let names = List.map name param_ids in
      Printf.bprintf source "\nstatic ocamlcc_embedded_value %s(%s)\n{\n"
        (name id) (parameters names);
      let is_loop = has_self_recur id fn.body in
      (* Exclude self from arities so non-tail self-recursion is rejected. *)
      let body_arities = Ident.Map.remove id arities in
      let ctx = {
        arities = body_arities;
        self_id = id;
        self_params = if is_loop then Some param_ids else None;
        next_label = ref 0;
      } in
      if is_loop then begin
        Buffer.add_string source "    for (;;) {\n";
        emit_body source ctx [] 8 Return fn.body;
        Buffer.add_string source "    }\n"
      end else
        emit_body source ctx [] 4 Return fn.body;
      Buffer.add_string source "}\n";
      if Ident.Set.mem id roots then begin
        let symbol = exported_name modname id in
        let names = List.mapi (fun i _ -> "arg" ^ string_of_int i) names in
        Printf.bprintf header "ocamlcc_embedded_value %s(%s);\n" symbol (parameters names);
        Printf.bprintf source "\nocamlcc_embedded_value %s(%s)\n{\n    return %s(%s);\n}\n"
          symbol (parameters names) (name id) (String.concat ", " names)
      end) functions;
    Buffer.add_string header "\n#ifdef __cplusplus\n}\n#endif\n\n#endif\n";
    Ok { source = Buffer.contents source; header = Buffer.contents header }
  with Unsupported feature -> Error ("embedded C does not support " ^ feature)
