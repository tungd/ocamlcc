open Contracts
open Printf

type obligation = {
  kind : string;
  loc : Location.t;
  inputs : (string * string) list;
  smt : string;
  feasibility : bool;
}

type value =
  | Unit
  | Scalar of sort * string
  | Vector of value * sort * string * string
  | Optional of value * value option

type region_state = {
  element : sort;
  region_id : string;
  init_data : string;
  mutable cur_data : string;
}

type t = {
  bits : int;
  spec : Contracts.t;
  program : Buffer.t;
  mutable next : int;
  mutable reads : int;
  mutable inputs : (string * string) list;
  mutable bindings : (string * value) list;
  regions : (string, region_state) Hashtbl.t;
  mutable region_order : string list;
  mutable guard : value;
  mutable checks : obligation list;
}

exception Unsupported of Location.t * string
let unsupported loc reason = raise (Unsupported (loc, reason))
let scalar loc sort = function
  | Scalar (s, name) when sort = s -> name
  | _ -> unsupported loc "unexpected operand type"

let bool b = Scalar (Bool, string_of_bool b)
let unit_val = Unit
let bv width = sprintf "(_ BitVec %d)" width
let typ t = function
  | Int -> bv t.bits
  | Bool -> "Bool"
  | _ -> unsupported t.spec.loc "nested containers"

let integer t loc n =
  let min = -1 lsl (t.bits - 1) in
  if n < min || n > lnot min then unsupported loc "literal outside target integer range";
  let magnitude = sprintf "(_ bv%Ld %d)" (Int64.abs (Int64.of_int n)) t.bits in
  Scalar (Int, if n < 0 then "(bvneg " ^ magnitude ^ ")" else magnitude)

let fresh t =
  let v = "v" ^ string_of_int t.next in
  t.next <- t.next + 1;
  v

let define t sort expr =
  let v = fresh t in
  bprintf t.program "(define-fun %s () %s %s)\n" v (typ t sort) expr;
  Scalar (sort, v)

let input t label sort =
  let name = fresh t in
  bprintf t.program "(declare-const %s %s)\n" name (typ t sort);
  t.inputs <- (label, name) :: t.inputs;
  Scalar (sort, name)

let parameter t (name, sort) =
  let value = match sort with
    | Contracts.Unit -> Unit
    | Contracts.Option element ->
        let present = input t (name ^ ".is_some") Bool in
        Optional (present, Some (input t (name ^ ".value") element))
    | Contracts.Array element ->
        let length = input t (name ^ ".length") Int in
        let data = fresh t in
        let region = fresh t in
        bprintf t.program "(assert (bvsge %s (_ bv0 %d)))\n(declare-const %s %s)\n(declare-const %s (Array %s %s))\n"
          (scalar t.spec.loc Int length) t.bits region (bv t.bits) data (bv t.bits) (typ t element);
        (* Native array payloads occupy eight bytes per element and fit
           a uint32 size. Embedded blocks store a uint16 field count. *)
        bprintf t.program "(assert (bvsle %s (_ bv%d %d)))\n"
          (scalar t.spec.loc Int length) (if t.bits = 31 then 65535 else 536870911) t.bits;
        Hashtbl.replace t.regions name { element; region_id = region; init_data = data; cur_data = data };
        t.region_order <- t.region_order @ [name];
        Vector (length, element, region, name)
    | _ -> input t name sort in
  name, value

let path t = t.guard
let arguments t = List.map snd t.bindings

let branch t guard condition truth =
  let name = scalar t.spec.loc Bool in
  let test = if truth then name condition else sprintf "(not %s)" (name condition) in
  define t Bool (sprintf "(and %s %s)" (name guard) test)

let optional payload = Optional (bool (Option.is_some payload), payload)
let option_parts loc = function
  | Optional (present, payload) -> present, payload
  | _ -> unsupported loc "expected an option"

let rec merge t loc condition yes no =
  match yes, no with
  | Unit, Unit -> Unit
  | Scalar (s, y), Scalar (s', n) when s = s' ->
      define t s (sprintf "(ite %s %s %s)" (scalar loc Bool condition) y n)
  | Optional (a, x), Optional (b, y) ->
      let payload = match x, y with
        | Some x, Some y -> Some (merge t loc condition x y)
        | None, z | z, None -> z in
      Optional (merge t loc condition a b, payload)
  | _ -> unsupported loc "conditional container result"

let check ?(feasibility=false) t loc kind guard property =
  let goal = sprintf "(assert (and %s (not %s)))\n" (scalar loc Bool guard) property in
  let smt = Buffer.contents t.program ^ (if feasibility then "; feasibility\n" else "") ^ goal in
  t.checks <- {kind; loc; inputs=List.rev t.inputs; smt; feasibility} :: t.checks

let binary t loc ~checked guard op a b =
  let int = scalar loc Int and boolean = scalar loc Bool in
  let apply s f a b = define t s (sprintf "(%s %s %s)" f a b) in
  match op with
  | And | Or | Implies ->
      let f = if op = And then "and" else if op = Or then "or" else "=>" in
      apply Bool f (boolean a) (boolean b)
  | Eq | Ne ->
      (match a with
       | Scalar (s, x) -> apply Bool (if op = Eq then "=" else "distinct") x (scalar loc s b)
       | _ -> unsupported loc "container comparison")
  | Lt | Le | Gt | Ge ->
      let f = match op with Lt -> "bvslt" | Le -> "bvsle" | Gt -> "bvsgt" | _ -> "bvsge" in
      apply Bool f (int a) (int b)
  | Add | Sub | Mul | Div | Mod ->
      let x = int a and y = int b in
      let f = match op with
        | Add -> "bvadd" | Sub -> "bvsub" | Mul -> "bvmul" | Div -> "bvsdiv" | _ -> "bvsrem" in
      let result = apply Int f x y in
      if op = Div || op = Mod then
        check t loc (if checked then "contract division" else "division") guard
          (sprintf "(distinct %s (_ bv0 %d))" y t.bits);
      if checked && op <> Mod then begin
        (* One more bit suffices for a sum, difference or min_int / -1.
           Multiplication requires the entire double-width product. *)
        let extend v = sprintf "((_ sign_extend %d) %s)" (if op = Mul then t.bits else 1) v in
        check t loc "contract overflow" guard
          (sprintf "(= %s (%s %s %s))" (extend (int result)) f (extend x) (extend y))
      end;
      result

let length loc = function
  | Vector (n, _, _, _) -> n
  | _ -> unsupported loc "expected an array"

let negate t loc a = define t Bool (sprintf "(not %s)" (scalar loc Bool a))

let primitive t loc guard name args =
  let op = function
    | "%addint" -> Add | "%subint" -> Sub | "%mulint" -> Mul
    | "%divint" -> Div | "%modint" -> Mod | "%equal" -> Eq | "%notequal" -> Ne
    | "%lessthan" -> Lt | "%lessequal" -> Le | "%greaterthan" -> Gt | "%greaterequal" -> Ge
    | "%sequand" -> And | "%sequor" -> Or
    | name -> unsupported loc ("unmodeled primitive " ^ name) in
  match name, args with
  | "%boolnot", [v] -> negate t loc v
  | "%negint", [v] -> binary t loc ~checked:false guard Sub (integer t loc 0) v
  | "%array_length", [v] -> length loc v
  | "%array_safe_get", [Vector (n, element, _region, name); index] ->
      let i = scalar loc Int index in
      check t loc "bounds" guard
        (sprintf "(and (bvsge %s (_ bv0 %d)) (bvslt %s %s))" i t.bits i (scalar loc Int n));
      let rstate = Hashtbl.find t.regions name in
      (* Retain selected values in scalar models, including the index
         when it is itself computed. Array sharing stays in the SMT term. *)
      let label = sprintf "%s.read%d" name t.reads in
      t.reads <- t.reads + 1;
      let observe field sort expression =
        let value = input t (label ^ field) sort in
        bprintf t.program "(assert (= %s %s))\n" (scalar loc sort value) expression;
        value in
      ignore (observe ".index" Int i);
      observe ".value" element (sprintf "(select %s %s)" rstate.cur_data i)
  | "%array_safe_set", [Vector (n, element, reg, name); index; newval] ->
      let i = scalar loc Int index and v = scalar loc element newval in
      check t loc "bounds" guard
        (sprintf "(and (bvsge %s (_ bv0 %d)) (bvslt %s %s))" i t.bits i (scalar loc Int n));
      Option.iter (fun (w : Contracts.name_set_clause) ->
        if not (List.mem name w.names) then
          check t loc "region write" guard "false";
        List.iter (fun other_name ->
          if other_name <> name && not (List.mem other_name w.names) then
            match Hashtbl.find_opt t.regions other_name with
            | Some other when other.element = element ->
                check t loc "alias write" guard (sprintf "(distinct %s %s)" reg other.region_id)
            | _ -> ()) t.region_order) t.spec.writes;
      let arr_typ = sprintf "(Array %s %s)" (bv t.bits) (typ t element) in
      let g = scalar loc Bool guard in
      let rstate = Hashtbl.find t.regions name in
      let next_data = fresh t in
      bprintf t.program "(define-fun %s () %s (ite %s (store %s %s %s) %s))\n"
        next_data arr_typ g rstate.cur_data i v rstate.cur_data;
      rstate.cur_data <- next_data;
      List.iter (fun other_name ->
        if other_name <> name then
          match Hashtbl.find_opt t.regions other_name with
          | Some other when other.element = element ->
              let next_other = fresh t in
              bprintf t.program "(define-fun %s () %s (ite (and %s (= %s %s)) (store %s %s %s) %s))\n"
                next_other arr_typ g reg other.region_id other.cur_data i v other.cur_data;
              other.cur_data <- next_other
          | _ -> ()) t.region_order;
      Unit
  | _, [a; b] -> binary t loc ~checked:false guard (op name) a b
  | _ -> unsupported loc ("unmodeled application " ^ name)

let clause t (c : clause) =
  let loc = c.loc in
  let select_element ~old guard arr_e idx_e =
    match arr_e, idx_e with
    | Vector (n, element, _region, name), idx ->
        let i = scalar loc Int idx in
        check t loc "bounds" guard
          (sprintf "(and (bvsge %s (_ bv0 %d)) (bvslt %s %s))" i t.bits i (scalar loc Int n));
        let rstate = Hashtbl.find t.regions name in
        let data = if old then rstate.init_data else rstate.cur_data in
        define t element (sprintf "(select %s %s)" data i)
    | _ -> unsupported loc "expected array and integer index"
  in
  let rec emit guard = function
    | Var name -> List.assoc name t.bindings
    | Integer n -> integer t loc n
    | Boolean b -> bool b
    | Length x -> length loc (emit guard x)
    | Select (a, i) -> select_element ~old:false guard (emit guard a) (emit guard i)
    | Old_select (a, i) -> select_element ~old:true guard (emit guard a) (emit guard i)
    | Disjoint (a, b) ->
        (match emit guard a, emit guard b with
         | Vector (_, _, ra, _), Vector (_, _, rb, _) ->
             define t Bool (sprintf "(distinct %s %s)" ra rb)
         | _ -> unsupported loc "expected two arrays")
    | Is_some x -> fst (option_parts loc (emit guard x))
    | Get x ->
        let present, payload = option_parts loc (emit guard x) in
        check t loc "option access" guard (scalar loc Bool present);
        (match payload with
         | Some value -> value
         | None ->
             (* A successful presence check excludes this path. The SMT
                encoding still needs a well-sorted value in the dead arm. *)
             match t.spec.returns with
             | Option Int -> integer t loc 0
             | Option Bool -> bool false
             | _ -> unsupported loc "cannot infer absent payload type")
    | Neg x -> binary t loc ~checked:true guard Sub (integer t loc 0) (emit guard x)
    | Not x -> negate t loc (emit guard x)
    | Bin (op, a, b) ->
        let left = emit guard a in
        let right_guard = match op with
          | And | Implies -> branch t guard left true
          | Or -> branch t guard left false
          | _ -> guard in
        binary t loc ~checked:true guard op left (emit right_guard b)
  in emit t.guard c.expr

let create ~bits spec =
  let t = {bits; spec; next=0; reads=0; program=Buffer.create 1024; inputs=[]; bindings=[];
           regions=Hashtbl.create 8; region_order=[]; guard=bool true; checks=[]} in
  bprintf t.program "; %s\n(set-logic QF_AUFBV)\n" (String.escaped (canonical spec));
  t.bindings <- List.map (parameter t) spec.args;
  List.iter (fun c -> t.guard <- branch t t.guard (clause t c) true) spec.requires;
  if spec.requires <> [] then check ~feasibility:true t spec.loc "requires" t.guard "false";
  t

let finish t result =
  t.bindings <- (t.spec.result, result) :: t.bindings;
  List.iter (fun (c : clause) ->
    check t c.loc "ensures" t.guard (scalar c.loc Bool (clause t c))) t.spec.ensures;
  List.rev t.checks

let arbitrary_int t label = input t label Int

(* Earlier iterations of a loop may have stored to these arrays. The region
   and alias checks cover every store, so a write clause frames the others. *)
let forget_writes t =
  List.iter (fun name ->
    let written = match t.spec.writes with
      | Some (w : Contracts.name_set_clause) -> List.mem name w.names
      | None -> true in
    if written then begin
      let region = Hashtbl.find t.regions name in
      let data = fresh t in
      bprintf t.program "(declare-const %s (Array %s %s))\n"
        data (bv t.bits) (typ t region.element);
      region.cur_data <- data
    end) t.region_order

let prove t loc kind guard condition =
  check t loc kind guard (scalar loc Bool condition)

let restrict t condition truth =
  t.guard <- branch t t.guard condition truth
