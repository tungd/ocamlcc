open Anf_ir

module Value = struct
  type t = Unreachable | Integer of int | Block of int option | Varying

  let join a b = match a, b with
    | Unreachable, value | value, Unreachable -> value
    | Integer a, Integer b when a = b -> Integer a
    | Block a, Block b -> Block (if a = b then a else None)
    | _ -> Varying

  let atom env = function
    | Int n -> Integer n
    | Unit -> Integer 0
    | Char c -> Integer (Char.code c)
    | ConstBlock (tag, _) -> Block (Some tag)
    | Float _ | Int32 _ | Int64 _ | Nativeint _ | String _ | ConstFloatArray _ -> Block None
    | Var id -> Option.value ~default:Varying (Ident.Map.find_opt id env)
    | MutVar _ | ModuleSlot _ | BorrowedField _ -> Varying

  let bind id value env =
    match value with
    | Integer _ | Block _ -> Ident.Map.add id value env
    | Unreachable | Varying -> Ident.Map.remove id env

  let use env operand = match operand, atom env operand with
    | Var _, Integer n -> Int n
    | _ -> operand
end

module Integer = struct
  let wrap bits value =
    let padding = 64 - bits in
    Int64.(to_int (shift_right (shift_left value padding) padding))

  let boolean yes = if yes then 1 else 0

  let compare predicate a b =
    boolean (match predicate with
      | Lambda.Ceq -> a = b | Cne -> a <> b
      | Clt -> a < b | Cle -> a <= b | Cgt -> a > b | Cge -> a >= b)

  let binop bits op a b =
    let x = Int64.of_int a and y = Int64.of_int b in
    let finish v = Some (wrap bits v) in
    match op with
    | Add -> finish (Int64.add x y)
    | Sub -> finish (Int64.sub x y)
    | Mul -> finish (Int64.mul x y)
    | Div when b <> 0 -> finish (Int64.div x y)
    | Mod when b <> 0 -> finish (Int64.rem x y)
    | And -> finish (Int64.logand x y)
    | Or -> finish (Int64.logor x y)
    | Xor -> finish (Int64.logxor x y)
    | Lsl when 0 <= b && b < bits -> finish (Int64.shift_left x b)
    | Asr when 0 <= b && b < bits -> finish (Int64.shift_right x b)
    | Lsr when 0 <= b && b < bits ->
        let mask = Int64.pred (Int64.shift_left 1L bits) in
        finish (Int64.shift_right_logical (Int64.logand x mask) b)
    | Cmp op -> Some (compare op a b)
    | Compare_ints -> Some (Int.compare a b)
    | Isout | Compare_floats | Div | Mod | Lsl | Lsr | Asr -> None

  let unop bits op n = match op with
    | Neg -> Some (wrap bits (Int64.neg (Int64.of_int n)))
    | Not when n = 0 || n = 1 -> Some (1 - n)
    | Not -> None
    | Offset k -> Some (wrap bits (Int64.add (Int64.of_int n) (Int64.of_int k)))
    | Isint -> Some 1
    | String_length | Array_length -> None
end

module Exit = struct
  module Labels = Map.Make (Int)

  type arrivals = Unreached | Values of Value.t list | Unknown
  type t = arrivals ref Labels.t

  let empty = Labels.empty
  let enter exits label =
    let incoming = ref Unreached in
    Labels.add label incoming exits, incoming

  let arrive exits label args =
    match Labels.find_opt label exits with
    | None -> ()
    | Some incoming ->
        incoming := (match !incoming with
          | Unreached -> Values args
          | Values previous when List.compare_lengths previous args = 0 ->
              Values (List.map2 Value.join previous args)
          | Values _ | Unknown -> Unknown)
end

let rewrite_computation ~validate bits env expr =
  let use = Value.use env in
  let result original = function
    | Some n ->
        if validate then (
          match Sccp_validation.check ~int_bits:bits ~before:original ~result:n with
          | Ok () -> ()
          | Error message ->
              failwith (Printf.sprintf "Invalid %d-bit SCCP fold: %s" bits message));
        Atom (Int n), Value.Integer n
    | None -> original, Value.Varying
  in
  match expr with
  | Atom atom -> Atom (use atom), Value.atom env atom
  | MakeBlock (tag, _, _) -> expr, Value.Block (Some tag)
  | MakeArray _ | BoxScalar _ | Fun _ -> expr, Value.Block None
  | Binop (op, lhs, rhs) ->
      let ce = Binop (op, use lhs, use rhs) in
      (match Value.atom env lhs, Value.atom env rhs with
       | Integer a, Integer b -> result ce (Integer.binop bits op a b)
       | _ -> ce, Value.Varying)
  | Unop (op, value) ->
      let ce = Unop (op, use value) in
      (match Value.atom env value with
       | Integer n -> result ce (Integer.unop bits op n)
       | Block _ when op = Isint -> Atom (Int 0), Value.Integer 0
       | _ -> ce, Value.Varying)
  | IntSelect (op, lhs, rhs) ->
      let ce = IntSelect (op, use lhs, use rhs) in
      (match Value.atom env lhs, Value.atom env rhs with
       | Integer a, Integer b ->
           let selected = match op with Builtins.Min -> min a b | Max -> max a b in
           result ce (Some selected)
       | _ -> ce, Value.Varying)
  | ScalarApp (fn, sig_, args) ->
      let args = List.map (function
        | Boxed_arg a -> Boxed_arg (use a)
        | Scalar_arg _ as s -> s) args
      in
      ScalarApp (fn, sig_, args), Value.Varying
  | DirectScalarApp (target, sym, sig_, args) ->
      let args = List.map (function
        | Boxed_arg a -> Boxed_arg (use a)
        | Scalar_arg _ as s -> s) args
      in
      DirectScalarApp (target, sym, sig_, args), Value.Varying
  | expr -> expr, Value.Varying

let run ?(int_bits = 63) program =
  let validate = Sys.getenv_opt "OCC_VALIDATE_SCCP" = Some "1" in
  let rec rewrite exits env expr =
    let visit = rewrite exits env in
    let use = Value.use env in
    let tails first second =
      let first, a = visit first in
      let second, b = visit second in
      first, second, Value.join a b
    in
    let branches condition yes no rebuild =
      match Value.atom env condition with
      | Integer n -> visit (if n = 0 then no else yes)
      | _ ->
          let yes, no, value = tails yes no in
          rebuild (use condition) yes no, value
    in
    let visit_arms arms =
      List.fold_left_map (fun current (key, arm) ->
        let arm, value = visit arm in
        Value.join current value, (key, arm)) Value.Unreachable arms
    in
    let visit_fallback = function
      | None -> None, Value.Unreachable
      | Some arm -> let arm, value = visit arm in Some arm, value
    in
    match expr with
    | Halt atom -> Halt (use atom), Value.atom env atom
    | HaltScalar _ -> expr, Value.Varying
    | Let (id, Fun def, body) ->
        let def = function_body env def in
        let body, value = rewrite exits (Value.bind id (Value.Block None) env) body in
        Let (id, Fun def, body), value
    | Let (id, ce, body) ->
        let ce, bound = rewrite_computation ~validate int_bits env ce in
        let body, value = rewrite exits (Value.bind id bound env) body in
        Let (id, ce, body), value
    | MutLet (id, ce, body) ->
        let ce, _ = rewrite_computation ~validate int_bits env ce in
        let body, value = visit body in
        MutLet (id, ce, body), value
    | LetJoin (id, first, second) ->
        let first, inner = visit first in
        (match inner with
         | Unreachable -> first, Value.Unreachable
         | _ ->
             let second, value = rewrite exits (Value.bind id inner env) second in
             LetJoin (id, first, second), value)
    | LetRec (bindings, body) ->
        let env = List.fold_left (fun env rb -> Value.bind rb.id (Value.Block None) env) env bindings in
        let bindings = List.map (fun rb -> { rb with def = function_body env rb.def }) bindings in
        let body, value = rewrite exits env body in
        LetRec (bindings, body), value
    | If (cond, yes, no) -> branches cond yes no (fun cond yes no -> If (cond, yes, no))
    | ScalarIf (rep, cond, yes, no) ->
        branches cond yes no (fun cond yes no -> ScalarIf (rep, cond, yes, no))
    | Switch (value, cases) ->
        let case key arms =
          match List.assoc_opt key arms with Some _ as found -> found | None -> cases.fail
        in
        let selected = match Value.atom env value with
          | Integer n -> case n cases.consts
          | Block (Some tag) -> case tag cases.blocks
          | _ -> None
        in
        (match selected with
         | Some arm -> visit arm
         | None ->
             let a, consts = visit_arms cases.consts in
             let b, blocks = visit_arms cases.blocks in
             let fail, c = visit_fallback cases.fail in
             Switch (use value, { cases with consts; blocks; fail }), Value.join (Value.join a b) c)
    | StringSwitch (value, arms, fail) ->
        let a, arms = visit_arms arms in
        let fail, b = visit_fallback fail in
        StringSwitch (value, arms, fail), Value.join a b
    | StaticCatch (body, label, params, handler, rep) ->
        let within_body, incoming = Exit.enter exits label in
        let body, normal = rewrite within_body env body in
        (match !incoming with
         | Exit.Unreached -> body, normal
         | Exit.Values args when List.compare_lengths params args = 0 ->
             let handler_env = List.fold_left2 (fun env id arg -> Value.bind id arg env) env params args in
             let handler, caught = rewrite exits handler_env handler in
             (match body, rep with
             | StaticRaise (target, args), None when target = label ->
                 List.fold_right2 (fun id arg next -> Let (id, Atom arg, next)) params args handler, caught
             | _ -> StaticCatch (body, label, params, handler, rep), Value.join normal caught)
         | Exit.Values _ | Exit.Unknown ->
             let handler_env = List.fold_left (fun env id -> Ident.Map.remove id env) env params in
             let handler, caught = rewrite exits handler_env handler in
             StaticCatch (body, label, params, handler, rep), Value.join normal caught)
    | StaticRaise (label, args) ->
        Exit.arrive exits label (List.map (Value.atom env) args);
        StaticRaise (label, List.map use args), Value.Unreachable
    | TryWith (body, exn, handler) ->
        let body, handler, value = tails body handler in
        TryWith (body, exn, handler), value
    | While (test, body) ->
        let test, _ = visit test in
        let body, _ = visit body in
        While (test, body), Value.Integer 0
    | For (id, first, last, dir, body) ->
        let body, _ = visit body in
        For (id, use first, use last, dir, body), Value.Integer 0
    | Raise (kind, site, atom) -> Raise (kind, site, use atom), Value.Unreachable
    | Unwind -> Unwind, Value.Unreachable
    | CheckExn _ | Retain _ | Release _ | ReleaseMut _ | DropReuse _ | FreeReuse _
    | ShadowPush _ | ShadowPop _ ->
        invalid_arg "Anf_sccp.run expects ANF before ARC insertion"
  and function_body env def =
    let body, _ = rewrite Exit.empty env def.body in
    { def with body }
  in
  let code, _ = rewrite Exit.empty Ident.Map.empty program.code in
  { program with code }
