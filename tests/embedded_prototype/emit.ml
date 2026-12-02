(* Prototype C lowering for the post-ARC score fixture. *)

exception Unsupported of string

let unsupported feature = raise (Unsupported feature)

let name id =
  let identifier = Ident.unique_name id in
  let portable = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' as c -> c
    | _ -> '_'
  in
  "v_" ^ String.map portable identifier

let rec atom : Anf.atom -> string = function
  | Var id -> name id
  | Int n -> Printf.sprintf "arc_int(UINT32_C(0x%lx))" (Int32.of_int n)
  | BorrowedField ((0 | 1 as slot), owner) ->
      Printf.sprintf "arc_field(%s, %d)" (atom owner) slot
  | _ -> unsupported "value"

let computation arities : Anf.cexpr -> string = function
  | Atom value -> atom value
  | Binop (Add, a, b) -> Printf.sprintf "arc_add(%s, %s)" (atom a) (atom b)
  | Field ((0 | 1 as slot), _, owner) ->
      Printf.sprintf "arc_field(%s, %d)" (atom owner) slot
  | MakeBlock (0, _, [a; b]) -> Printf.sprintf "arc_pair(%s, %s)" (atom a) (atom b)
  | App (Var id, args) when Ident.Map.find_opt id arities = Some (List.length args) ->
      Printf.sprintf "%s(%s)" (name id) (String.concat ", " (List.map atom args))
  | _ -> unsupported "computation"

let rec emit_body out arities : Anf.aexpr -> unit = function
  | Halt value -> Printf.bprintf out "    return %s;\n" (atom value)
  | Let (_, PollFinalizers, CheckExn (_, Unwind, next)) ->
      (* This arena has no finalizer registration. Its poll cannot raise. *)
      emit_body out arities next
  | Let (id, rhs, next) ->
      Printf.bprintf out "    arc_value %s = %s;\n" (name id) (computation arities rhs);
      emit_body out arities next
  | Retain (id, next) ->
      Printf.bprintf out "    arc_retain(%s);\n" (name id);
      emit_body out arities next
  | Release (id, next) ->
      Printf.bprintf out "    arc_release(%s);\n" (name id);
      emit_body out arities next
  | _ -> unsupported "control flow or ARC operation"

let functions code =
  let rec collect definitions known : Anf.aexpr -> _ = function
    | Let (id, Fun fn, next)
      when Option.is_none fn.closure_owner && not fn.periodic_poll
           && fn.loop_scalars = [] ->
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

let emit code entry =
  let functions = functions code in
  let arities = List.fold_left (fun map (id, (fn : Anf.lfunction)) ->
      Ident.Map.add id (List.length fn.params) map) Ident.Map.empty functions in
  (match List.find_opt (fun (id, _) -> Ident.same id entry) functions with
  | Some (_, { Anf.params = [_, Lambda.Pintval]; return = Lambda.Pintval; _ }) -> ()
  | _ -> unsupported "run must have type int -> int");
  let out = Buffer.create 1024 in
  Buffer.add_string out "#include \"arc.h\"\n";
  List.iter (fun (id, (fn : Anf.lfunction)) ->
      let parameters = List.map (fun (id, _) -> "arc_value " ^ name id) fn.params in
      let parameters = match parameters with [] -> "void" | _ -> String.concat ", " parameters in
      Printf.bprintf out "\nstatic arc_value %s(%s)\n{\n" (name id) parameters;
      emit_body out arities fn.body;
      Buffer.add_string out "}\n") functions;
  Printf.bprintf out "\nint32_t embedded_score(int32_t input)\n{\n    return arc_to_int(%s(arc_int((uint32_t)input)));\n}\n"
    (name entry);
  Buffer.contents out

let compile filename =
  let open Sys_util.Result_syntax in
  let modname = Filename.basename filename |> Filename.remove_extension |> String.capitalize_ascii in
  let* lambda = Frontend.compile_implementation ~nopervasives:true ~nostdlib:true
      ~filename ~modname (Sys_util.read_file filename)
      |> Result.map_error (fun { Frontend.msg } -> msg) in
  let* anf, exported = Anf.lower ~use_builtins:false ~optimize:false ~collect_exports:true lambda in
  let* entry = match List.find_opt (fun (_, id) -> Ident.name id = "run") exported with
    | Some (_, id) -> Ok id
    | None -> Error "expected a top-level run function" in
  let anf, _, _ = Arc_pass.run_with_effects ~exported anf in
  Ok (emit anf.code entry)

let () =
  let fail message = prerr_endline ("embedded prototype: " ^ message); exit 1 in
  if Array.length Sys.argv <> 2 then fail "expected one .ml file";
  try match compile Sys.argv.(1) with
    | Ok source -> print_string source
    | Error message -> fail message
  with
  | Unsupported feature -> fail ("unsupported " ^ feature)
  | Sys_error message -> fail message
