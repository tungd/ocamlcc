(** Optional contracts attached to top-level [.mli] value declarations. *)
type sort = Int | Bool | Unit | Array of sort | Option of sort | Other

type capability = Clock | Filesystem | Network

let capability_name = function
  | Clock -> "clock"
  | Filesystem -> "filesystem"
  | Network -> "network"

let capability_of_name = function
  | "clock" -> Some Clock
  | "filesystem" -> Some Filesystem
  | "network" -> Some Network
  | _ -> None

let compare_capability a b = Stdlib.compare a b

type needs_clause = { caps : capability list; loc : Location.t }
type name_set_clause = { names : string list; loc : Location.t }

type op =
  | Add | Sub | Mul | Div | Mod
  | Lt | Le | Gt | Ge | Eq | Ne
  | And | Or | Implies

type expr =
  | Var of string
  | Integer of int
  | Boolean of bool
  | Bin of op * expr * expr
  | Not of expr
  | Neg of expr
  | Length of expr
  | Select of expr * expr
  | Old_select of expr * expr
  | Disjoint of expr * expr
  | Is_some of expr
  | Get of expr

type clause = { expr : expr; loc : Location.t }

type t = {
  name : string;
  args : (string * sort) list;
  result : string;
  returns : sort;
  needs : needs_clause option;
  writes : name_set_clause option;
  opens : name_set_clause option;
  borrows : name_set_clause option;
  closes : name_set_clause option;
  requires : clause list;
  ensures : clause list;
  loc : Location.t;
}

open Parsetree

exception Invalid of Location.t * string

let error loc fmt =
  Printf.ksprintf (fun why -> raise (Invalid (loc, why))) fmt

let rec strict_sort typ =
  match typ.ptyp_desc with
  | Ptyp_constr ({txt=Lident "int";_}, []) -> Int
  | Ptyp_constr ({txt=Lident "bool";_}, []) -> Bool
  | Ptyp_constr ({txt=Lident "unit";_}, []) -> Unit
  | Ptyp_constr ({txt=Lident "array";_}, [elt]) -> Array (strict_sort elt)
  | Ptyp_constr ({txt=Lident "option";_}, [elt]) ->
      (match strict_sort elt with
       | (Int | Bool) as scalar -> Option scalar
       | _ -> error typ.ptyp_loc "expected int option or bool option")
  | _ -> error typ.ptyp_loc "expected int, bool, unit, option or array"

let rec loose_sort typ =
  match typ.ptyp_desc with
  | Ptyp_constr ({txt=Lident "int";_}, []) -> Int
  | Ptyp_constr ({txt=Lident "bool";_}, []) -> Bool
  | Ptyp_constr ({txt=Lident "unit";_}, []) -> Unit
  | Ptyp_constr ({txt=Lident "array";_}, [elt]) ->
      (match loose_sort elt with Other -> Other | s -> Array s)
  | Ptyp_constr ({txt=Lident "option";_}, [elt]) ->
      (match loose_sort elt with
       | (Int | Bool) as scalar -> Option scalar
       | _ -> Other)
  | _ -> Other

module Formula = struct
  open Parser

  type input = { buf : Lexing.lexbuf; mutable token : Parser.token }

  let start (loc : Location.t) body =
    let p = loc.loc_start in
    let buf = Lexing.from_string (String.sub body 1 (String.length body - 1)) in
    Location.init buf p.pos_fname;
    Lexing.set_position buf {p with pos_cnum = p.pos_cnum + 3};
    Lexer.init ();
    {buf; token = Lexer.token buf}

  let advance p = p.token <- Lexer.token p.buf
  let here p = Location.curr p.buf
  let expect p token name =
    if p.token <> token then error (here p) "expected %s" name;
    advance p

  let identifier p = match p.token with
    | LIDENT ("needs" | "requires" | "ensures") -> error (here p) "expected a variable"
    | LIDENT name -> advance p; name
    | _ -> error (here p) "expected a variable"

  let binary p op a b =
    let x, tx = a and y, ty = b in
    let result = match op, tx, ty with
      | (Add | Sub | Mul | Div | Mod), Int, Int -> Int
      | (Lt | Le | Gt | Ge), Int, Int
      | (Eq | Ne), Int, Int
      | (Eq | Ne | And | Or | Implies), Bool, Bool -> Bool
      | _ -> error (here p) "incompatible operands"
    in
    Bin (op, x, y), result

  let rec operand p ~allow_old env =
    let loc = here p in
    let unary op = advance p; op (operand p ~allow_old env) in
    match p.token with
    | TRUE | FALSE ->
        let b = p.token = TRUE in advance p; Boolean b, Bool
    | INT (digits, None) ->
        (match int_of_string_opt digits with
         | Some n -> advance p; Integer n, Int
         | None -> error loc "integer literal out of range")
    | MINUS ->
        unary (function x, Int -> Neg x, Int | _ -> error loc "expected integer")
    | LIDENT "not" ->
        unary (function x, Bool -> Not x, Bool | _ -> error loc "expected boolean")
    | LIDENT "old" when not (List.mem_assoc "old" env) ->
        if not allow_old then error loc "old(...) is only allowed in ensures";
        advance p;
        expect p LPAREN "(";
        let inner = formula p ~allow_old:false env in
        expect p RPAREN ")";
        (match inner with
         | Select (a, i), elt -> Old_select (a, i), elt
         | _ -> error loc "expected old (Array.get ...)")
    | UIDENT "Option" ->
        advance p;
        expect p DOT ".";
        let member = identifier p in
        (match member, operand p ~allow_old env with
         | "is_some", (x, Option _) -> Is_some x, Bool
         | "get", (x, Option elt) -> Get x, elt
         | ("is_some" | "get"), _ -> error loc "expected option"
         | _ -> error loc "expected Option.is_some or Option.get")
    | UIDENT "Array" ->
        advance p;
        expect p DOT ".";
        (match p.token with
         | LIDENT "length" ->
             advance p;
             (match operand p ~allow_old env with
              | x, Array _ -> Length x, Int
              | _ -> error loc "expected array")
         | LIDENT "get" ->
             advance p;
             let arr = operand p ~allow_old env in
             let idx = operand p ~allow_old env in
             (match arr, idx with
              | (a, Array elt), (i, Int) -> Select (a, i), elt
              | _ -> error loc "expected array and int")
         | LIDENT "disjoint" ->
             advance p;
             let a = operand p ~allow_old env in
             let b = operand p ~allow_old env in
             (match a, b with
              | (x, Array s1), (y, Array s2) when s1 = s2 -> Disjoint (x, y), Bool
              | _ -> error loc "expected two arrays of the same type")
         | _ -> error (here p) "expected Array.length, Array.get or Array.disjoint")
    | LIDENT _ ->
        let v = identifier p in
        (match List.assoc_opt v env with
         | Some s -> Var v, s
         | None -> error loc "unbound variable %s" v)
    | LPAREN ->
        advance p;
        let x = formula p ~allow_old env in expect p RPAREN ")"; x
    | _ -> error loc "expected an expression"

  and chain p ~allow_old env next operator =
    let rec loop a = match operator p.token with
      | None -> a
      | Some op -> advance p; loop (binary p op a (next p ~allow_old env))
    in loop (next p ~allow_old env)

  and product p ~allow_old env = chain p ~allow_old env operand (function
    | STAR -> Some Mul | INFIXOP3 "/" -> Some Div | INFIXOP3 "mod" -> Some Mod
    | _ -> None)

  and sum p ~allow_old env = chain p ~allow_old env product (function
    | PLUS -> Some Add | MINUS -> Some Sub | _ -> None)

  and comparison p ~allow_old env =
    let comparator = function
      | LESS -> Some Lt | INFIXOP0 "<=" -> Some Le
      | GREATER -> Some Gt | INFIXOP0 ">=" -> Some Ge
      | EQUAL -> Some Eq | INFIXOP0 "<>" -> Some Ne
      | _ -> None
    in
    let rec loop left acc = match comparator p.token with
      | None -> Option.value acc ~default:left
      | Some op ->
          advance p;
          let right = sum p ~allow_old env in
          let part = binary p op left right in
          let joined = match acc with None -> part | Some prev -> binary p And prev part in
          loop right (Some joined)
    in loop (sum p ~allow_old env) None

  and conjunction p ~allow_old env = chain p ~allow_old env comparison (function
    | AMPERAMPER -> Some And | _ -> None)

  and formula p ~allow_old env =
    let a = chain p ~allow_old env conjunction (function BARBAR -> Some Or | _ -> None) in
    if p.token = MINUSGREATER then (advance p; binary p Implies a (formula p ~allow_old env))
    else a

  let contract loc body value =
    let p = start loc body in
    let result = identifier p in
    expect p EQUAL "=";
    let name = identifier p in
    if name <> value.pval_name.txt then
      error loc "expected a contract for %s, got %s" value.pval_name.txt name;
    let rec signature args has_labelled typ = match typ.ptyp_desc with
      | Ptyp_arrow (label, arg, rest) ->
          let x = identifier p in
          if x = result || List.exists (fun (n, _, _) -> n = x) args then
            error loc "duplicate variable %s" x;
          let is_labelled = label <> Asttypes.Nolabel in
          let s = if is_labelled then Other else loose_sort arg in
          signature ((x, s, arg) :: args) (has_labelled || is_labelled) rest
      | _ -> List.rev args, has_labelled, typ
    in
    let raw_args, has_labelled, return_typ = signature [] false value.pval_type in
    if raw_args = [] then error loc "a contract requires a function";
    let args = List.map (fun (x, s, _) -> x, s) raw_args in
    let returns = loose_sort return_typ in
    let value_checked = ref false in
    let ensure_value_signature () =
      if not !value_checked then begin
        if has_labelled then error loc "labelled and optional arguments are unsupported";
        List.iter (fun (_, _, arg_typ) -> ignore (strict_sort arg_typ)) raw_args;
        ignore (strict_sort return_typ);
        value_checked := true
      end
    in
    let clause ~allow_old env =
      ensure_value_signature ();
      let loc = here p in
      advance p;
      match formula p ~allow_old env with
      | expr, Bool -> {expr; loc}
      | _ -> error loc "contract clause must be boolean"
    in
    let needs_clause has_needs =
      let nloc = here p in
      if has_needs <> None then error nloc "duplicate needs clause";
      advance p;
      expect p LBRACE "{";
      let rec items acc = match p.token with
        | RBRACE -> advance p; List.rev acc
        | LIDENT cap_name ->
            let cloc = here p in
            let cap = match capability_of_name cap_name with
              | Some cap -> cap
              | None -> error cloc "unknown capability %s" cap_name
            in
            if List.mem cap acc then error cloc "duplicate capability %s" cap_name;
            advance p;
            (match p.token with
             | COMMA ->
                 advance p;
                 if p.token = RBRACE then error (here p) "expected capability name"
                 else items (cap :: acc)
             | RBRACE -> advance p; List.rev (cap :: acc)
             | _ -> error (here p) "expected , or }")
        | _ -> error (here p) "expected capability name or }"
      in
      let caps = List.sort compare_capability (items []) in
      Some {caps; loc = nloc}
    in
    let name_set_clause keyword existing valid_names =
      let nloc = here p in
      if existing <> None then error nloc "duplicate %s clause" keyword;
      advance p;
      expect p LBRACE "{";
      let rec items acc = match p.token with
        | RBRACE -> advance p; List.rev acc
        | LIDENT item_name ->
            let iloc = here p in
            if not (List.mem item_name valid_names) then
              error iloc "invalid %s target %s" keyword item_name;
            if List.mem item_name acc then
              error iloc "duplicate %s target %s" keyword item_name;
            advance p;
            (match p.token with
             | COMMA ->
                 advance p;
                 if p.token = RBRACE then error (here p) "expected identifier"
                 else items (item_name :: acc)
             | RBRACE -> advance p; List.rev (item_name :: acc)
             | _ -> error (here p) "expected , or }")
        | _ -> error (here p) "expected identifier or }"
      in
      let names = List.sort String.compare (items []) in
      Some { names; loc = nloc }
    in
    let array_arg_names =
      List.filter_map (function (x, Array _) -> Some x | _ -> None) args
    in
    let arg_names = List.map fst args in
    let rec clauses needs writes opens borrows closes pre post = match p.token with
      | LIDENT "needs" -> clauses (needs_clause needs) writes opens borrows closes pre post
      | LIDENT "writes" ->
          let w = name_set_clause "writes" writes array_arg_names in
          clauses needs w opens borrows closes pre post
      | LIDENT "opens" ->
          let o = name_set_clause "opens" opens [result] in
          clauses needs writes o borrows closes pre post
      | LIDENT "borrows" ->
          let b = name_set_clause "borrows" borrows arg_names in
          clauses needs writes opens b closes pre post
      | LIDENT "closes" ->
          let cl = name_set_clause "closes" closes arg_names in
          clauses needs writes opens borrows cl pre post
      | LIDENT "requires" ->
          clauses needs writes opens borrows closes (clause ~allow_old:false args :: pre) post
      | LIDENT "ensures" ->
          clauses needs writes opens borrows closes pre
            (clause ~allow_old:true ((result, returns)::args) :: post)
      | EOF when pre <> [] || post <> [] || needs <> None
                 || writes <> None || opens <> None || borrows <> None || closes <> None ->
          (match borrows, closes with
           | Some b, Some cl ->
               List.iter (fun n ->
                 if List.mem n cl.names then
                   error cl.loc "parameter %s cannot be both borrowed and closed" n) b.names
           | _ -> ());
          {name; args; result; returns; needs; writes; opens; borrows; closes;
           requires=List.rev pre; ensures=List.rev post; loc}
      | _ -> error (here p) "expected needs, writes, opens, borrows, closes, requires or ensures"
    in clauses None None None None None [] []
end

let collect ~filename source =
  let buf = Lexing.from_string source in
  Location.init buf filename;
  try
    let signature = List.rev (Parse.interface buf) in
    let comments = Lexer.comments () in
    let attach acc (body, (loc : Location.t)) =
      if not (String.starts_with ~prefix:"@" body) then acc else
      let precedes item = item.psig_loc.loc_start.pos_cnum < loc.loc_start.pos_cnum in
      match List.find_opt precedes signature with
      | Some {psig_desc=Psig_value value; psig_loc; _}
        when psig_loc.loc_end.pos_cnum <= loc.loc_start.pos_cnum ->
          let c = Formula.contract loc body value in
          let same_decl item = match item.psig_desc with
            | Psig_value v -> v.pval_name.txt = c.name
            | _ -> false
          in
          if List.length (List.filter same_decl signature) <> 1 then
            error loc "ambiguous declaration for %s" c.name;
          if List.exists (fun prior -> prior.name = c.name) acc then
            error loc "duplicate contract for %s" c.name;
          c :: acc
      | _ -> error loc "expected a preceding top-level val declaration"
    in
    let add (specs, invalid) ((_, loc) as comment) =
      try attach specs comment, invalid with
      | Invalid (loc, reason) -> specs, (loc, reason) :: invalid
      | (Syntaxerr.Error _ | Lexer.Error _ | Parser.Error) as exn ->
          specs, (loc, Format.asprintf "%a" Location.report_exception exn) :: invalid
    in
    let specs, invalid = List.fold_left add ([], []) comments in
    List.rev specs, List.rev invalid
  with
  | (Syntaxerr.Error _ | Lexer.Error _ | Parser.Error) as exn ->
      [], [Location.curr buf, Format.asprintf "%a" Location.report_exception exn]

let parse ~filename source =
  match collect ~filename source with
  | specs, [] -> Ok specs
  | _, (loc, reason) :: _ ->
      let p = loc.loc_start in
      Error (Printf.sprintf "%s:%d:%d: contract: %s" p.pos_fname p.pos_lnum
        (p.pos_cnum - p.pos_bol + 1) reason)

let operator = function
  | Add -> "+" | Sub -> "-" | Mul -> "*" | Div -> "/" | Mod -> "mod"
  | Lt -> "<" | Le -> "<=" | Gt -> ">" | Ge -> ">=" | Eq -> "=" | Ne -> "<>"
  | And -> "&&" | Or -> "||" | Implies -> "->"

let canonical c =
  let b = Buffer.create 128 in
  let add = Buffer.add_string b in
  let rec emit = function
    | Integer n -> add (string_of_int n)
    | Boolean v -> add (string_of_bool v)
    | Var name -> add name
    | Neg x -> add "(- "; emit x; add ")"
    | Not x -> add "(not "; emit x; add ")"
    | Length x -> add "(Array.length "; emit x; add ")"
    | Select (a, i) -> add "(Array.get "; emit a; add " "; emit i; add ")"
    | Old_select (a, i) -> add "(old (Array.get "; emit a; add " "; emit i; add "))"
    | Disjoint (a, b) -> add "(Array.disjoint "; emit a; add " "; emit b; add ")"
    | Is_some x -> add "(Option.is_some "; emit x; add ")"
    | Get x -> add "(Option.get "; emit x; add ")"
    | Bin (op, x, y) ->
        add "("; emit x; add " "; add (operator op); add " "; emit y; add ")"
  in
  let clause name clause = add name; emit clause.expr in
  let emit_names label = Option.iter (fun (n : name_set_clause) ->
    add (" " ^ label ^ " {");
    add (String.concat ", " n.names);
    add "}")
  in
  add c.result; add " = "; add c.name;
  List.iter (fun (x, _) -> add " "; add x) c.args;
  Option.iter (fun (n : needs_clause) ->
    add " needs {";
    add (String.concat ", " (List.map capability_name n.caps));
    add "}") c.needs;
  emit_names "writes" c.writes;
  emit_names "opens" c.opens;
  emit_names "borrows" c.borrows;
  emit_names "closes" c.closes;
  List.iter (clause " requires ") c.requires;
  List.iter (clause " ensures ") c.ensures;
  Buffer.contents b

module Wrapper = struct
  open Ast_helper

  let loc name = Location.mkloc name !default_loc
  let id name = Exp.ident (loc (Longident.Lident name))
  let std name = Exp.ident (loc (Option.get (Longident.unflatten ["Stdlib"; name])))
  let apply f args = Exp.apply f (List.map (fun x -> Asttypes.Nolabel, x) args)
  let call name args = apply (std name) args
  let int n = Exp.constant (Const.int n)
  let bool b = Exp.construct (loc (Longident.Lident (string_of_bool b))) None
  let let_in name value body = Exp.let_ Nonrecursive [Vb.mk (Pat.var (loc name)) value] body
  let choose test yes no = Exp.ifthenelse test yes (Some no)
  let violation msg = call "invalid_arg" [Exp.constant (Const.string msg)]

  let arithmetic msg op left right =
    let a = id "__a" and b = id "__b" and r = id "__r" in
    let zero = int 0 and minus_one = int (-1) in
    let eq x y = call "=" [x;y] and lt x y = call "<" [x;y] in
    let minimum x = eq x (std "min_int") in
    let overflow = violation (msg ^ " (arithmetic overflow)") in
    let operation = call (operator op) [a;b] in
    let check condition = let_in "__r" operation (choose condition overflow r) in
    let body = match op with
      | Add | Sub ->
          let lo, hi = if op = Add then a,r else r,a in
          check (choose (lt b zero) (lt lo hi) (lt hi lo))
      | Mul ->
          choose (eq a zero) zero
            (choose (call "&&" [eq a minus_one; minimum b]) overflow
               (check (call "<>" [call "/" [r;a];b])))
      | Div | Mod ->
          choose (eq b zero) (violation (msg ^ " (division by zero)"))
            (choose (call "&&" [minimum a; eq b minus_one])
               (if op = Div then overflow else zero) operation)
      | _ -> assert false
    in
    let_in "__a" left (let_in "__b" right body)

  let member module_name name args =
    let path = Option.get (Longident.unflatten ["Stdlib"; module_name; name]) in
    apply (Exp.ident (loc path)) args

  let rec collect_old_vars acc = function
    | Old_select (a, i) ->
        let acc = match a with Var name when not (List.mem name acc) -> name :: acc | _ -> acc in
        collect_old_vars (collect_old_vars acc a) i
    | Select (a, i) | Disjoint (a, i) | Bin (_, a, i) ->
        collect_old_vars (collect_old_vars acc a) i
    | Not x | Neg x | Length x | Is_some x | Get x -> collect_old_vars acc x
    | Var _ | Integer _ | Boolean _ -> acc

  let condition ~old_names names msg =
    let rec emit = function
      | Integer n -> int n
      | Boolean b -> bool b
      | Var name -> id (List.assoc name names)
      | Not x -> call "not" [emit x]
      | Neg x -> arithmetic msg Sub (int 0) (emit x)
      | Length x -> member "Array" "length" [emit x]
      | Select (a, i) -> member "Array" "get" [emit a; emit i]
      | Old_select (Var name, i) ->
          let old_arr = List.assoc name old_names in
          member "Array" "get" [id old_arr; emit i]
      | Old_select (a, i) -> member "Array" "get" [emit a; emit i]
      | Disjoint (a, b) -> call "!=" [emit a; emit b]
      | Is_some x -> member "Option" "is_some" [emit x]
      | Get x ->
          let v = id "__option" in
          let_in "__option" (emit x)
            (choose (member "Option" "is_some" [v]) (member "Option" "get" [v])
               (violation (msg ^ " (Option.get None)")))
      | Bin (Implies, a, b) -> choose (emit a) (emit b) (bool true)
      | Bin ((Add | Sub | Mul | Div | Mod as op), a, b) -> arithmetic msg op (emit a) (emit b)
      | Bin (op, a, b) -> call (operator op) [emit a; emit b]
    in emit

  let export c =
    let args = List.mapi (fun i (name, _) -> name, "__arg" ^ string_of_int i) c.args in
    let result = "__result" in
    let old_vars =
      List.fold_left (fun acc cl -> collect_old_vars acc cl.expr) [] c.ensures |> List.rev
    in
    let old_names = List.map (fun name -> name, "__old_" ^ name) old_vars in
    let check names kind (clause : clause) body =
      let p = clause.loc.loc_start in
      let msg = Printf.sprintf "%s:%d: %s %s" p.pos_fname p.pos_lnum c.name kind in
      with_default_loc {clause.loc with loc_ghost=true} (fun () ->
        choose (condition ~old_names names msg clause.expr) body (violation msg))
    in
    with_default_loc {c.loc with loc_ghost=true} (fun () ->
      let params = List.map (fun (_, name) ->
        {pparam_loc = !default_loc; pparam_desc = Pparam_val (Nolabel,None,Pat.var (loc name))}) args in
      let invoke = apply (id "__original") (List.map (fun (_, name) -> id name) args) in
      let post = List.fold_right (check ((c.result, result)::args) "ensures") c.ensures (id result) in
      let snapped =
        List.fold_right (fun orig_name acc ->
          let param_id = List.assoc orig_name args in
          let old_id = List.assoc orig_name old_names in
          let_in old_id (member "Array" "copy" [id param_id]) acc)
          old_vars (let_in result invoke post)
      in
      let body = List.fold_right (check args "requires") c.requires snapped in
      let fn = Exp.function_ params None (Pfunction_body body) in
      Str.value Nonrecursive [Vb.mk (Pat.var (loc c.name)) (let_in "__original" (id c.name) fn)])
end

let instrument contracts ast =
  let checked = List.filter (fun c -> c.requires <> [] || c.ensures <> []) contracts in
  Ok (ast @ List.map Wrapper.export checked)
