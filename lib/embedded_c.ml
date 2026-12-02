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
  | Binop (Cmp op, a, b) ->
      Printf.sprintf "ocamlcc_embedded_int(ocamlcc_embedded_to_int(%s) %s ocamlcc_embedded_to_int(%s))"
        (atom a) (comparison op) (atom b)
  | Field (slot, kind, owner) ->
      let load = match kind with
        | Anf.Immediate_field -> "ocamlcc_embedded_field"
        | _ -> "ocamlcc_embedded_field_owned"
      in
      Printf.sprintf "%s(%s, %d)" load (atom owner) slot
  | MakeBlock (0, _, ([ _ ] | [ _; _ ] | [ _; _; _ ] as fields)) ->
      Printf.sprintf "ocamlcc_embedded_block(%d, (const ocamlcc_embedded_value[]){%s})"
        (List.length fields) (String.concat ", " (List.map atom fields))
  | AllocReuse ({ primary; fallback }, 0, _, ([ _ ] | [ _; _ ] | [ _; _; _ ] as fields)) ->
      let fallback_expr = match fallback with None -> "0" | Some id -> name id in
      Printf.sprintf "ocamlcc_embedded_alloc_reuse(%s, %s, %d, (const ocamlcc_embedded_value[]){%s})"
        (name primary) fallback_expr (List.length fields)
        (String.concat ", " (List.map atom fields))
  | App (Var id, args) when Ident.Map.find_opt id arities = Some (List.length args) ->
      Printf.sprintf "%s(%s)" (name id) (String.concat ", " (List.map atom args))
  | _ -> unsupported "computation"

type destination = Return | Assign of Ident.t

let rec emit_body out arities indent destination code =
  let line fmt = Buffer.add_string out (String.make indent ' '); Printf.bprintf out fmt in
  let rest = emit_body out arities indent destination in
  match (code : Anf.aexpr) with
  | Halt value ->
      (match destination with
      | Return -> line "return %s;\n" (atom value)
      | Assign id -> line "%s = %s;\n" (name id) (atom value))
  | Let (_, PollFinalizers, CheckExn (_, _, next))
  | CheckExn (Finalizer_raise, _, next) ->
      (* The embedded arena has no finalizer registry. *)
      rest next
  | Let (id, rhs, next) ->
      line "ocamlcc_embedded_value %s = %s;\n" (name id) (computation arities rhs);
      rest next
  | LetJoin (id, rhs, next) ->
      line "ocamlcc_embedded_value %s;\n" (name id);
      emit_body out arities indent (Assign id) rhs;
      rest next
  | If (condition, yes, no) ->
      let branch = emit_body out arities (indent + 4) destination in
      line "if (%s != ocamlcc_embedded_int(0)) {\n" (atom condition);
      branch yes;
      line "} else {\n";
      branch no;
      line "}\n"
  | Retain (id, next) -> line "ocamlcc_embedded_retain(%s);\n" (name id); rest next
  | Release (id, next) -> line "ocamlcc_embedded_release(%s);\n" (name id); rest next
  | DropReuse (v, tok, next) ->
      line "ocamlcc_embedded_value %s = ocamlcc_embedded_drop_reuse(%s);\n" (name tok) (name v);
      rest next
  | FreeReuse (tok, next) ->
      line "ocamlcc_embedded_free_reuse(%s);\n" (name tok);
      rest next
  | _ -> unsupported "control flow or ARC operation"

let functions code =
  let rec collect definitions known : Anf.aexpr -> _ = function
    | Let (id, Fun fn, next)
      when Option.is_none fn.closure_owner && not fn.periodic_poll && fn.loop_scalars = [] ->
        let parameters = List.map fst fn.params in
        let inputs = List.fold_left (fun ids id -> Ident.Set.add id ids) known parameters in
        if not (Ident.Set.subset (Anf.free_vars fn.body) inputs) then
          unsupported "capturing closure";
        collect ((id, fn) :: definitions) (Ident.Set.add id known) next
    | Let (block, MakeBlock (0, _, exports), Halt (Var result))
      when Ident.same block result &&
           List.for_all (function Anf.Var id -> Ident.Set.mem id known | _ -> false) exports ->
        List.rev definitions
    | _ -> unsupported "module initializer"
  in
  collect [] Ident.Set.empty code

let reachable roots definitions =
  let _, kept = List.fold_right (fun (id, (fn : Anf.lfunction)) (needed, kept) ->
    if Ident.Set.mem id needed then
      Ident.Set.union needed (Anf.free_vars fn.body), (id, fn) :: kept
    else needed, kept) definitions (roots, []) in
  kept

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
      let names = List.map (fun (id, _) -> name id) fn.params in
      Printf.bprintf source "\nstatic ocamlcc_embedded_value %s(%s)\n{\n"
        (name id) (parameters names);
      emit_body source arities 4 Return fn.body;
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
