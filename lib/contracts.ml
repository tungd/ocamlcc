(** Optional contracts attached to top-level [.mli] value declarations. *)
type sort = Int | Bool | Array of sort | Option of sort | Other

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
  | Is_some of expr
  | Get of expr

type clause = { expr : expr; loc : Location.t }

type t = {
  name : string;
  args : (string * sort) list;
  result : string;
  returns : sort;
  needs : needs_clause option;
  requires : clause list;
  ensures : clause list;
  loc : Location.t;
}

open Parsetree

exception Invalid of string

let error (loc : Location.t) fmt =
  let p = loc.loc_start in
  Printf.ksprintf (fun why ->
    raise (Invalid (Printf.sprintf "%s:%d:%d: contract: %s"
      p.pos_fname p.pos_lnum (p.pos_cnum - p.pos_bol + 1) why))) fmt

let rec strict_sort typ =
  match typ.ptyp_desc with
  | Ptyp_constr ({txt=Lident "int";_}, []) -> Int
  | Ptyp_constr ({txt=Lident "bool";_}, []) -> Bool
  | Ptyp_constr ({txt=Lident "array";_}, [elt]) -> Array (strict_sort elt)
  | Ptyp_constr ({txt=Lident "option";_}, [elt]) ->
      (match strict_sort elt with
       | (Int | Bool) as scalar -> Option scalar
       | _ -> error typ.ptyp_loc "expected int option or bool option")
  | _ -> error typ.ptyp_loc "expected int, bool, option or array"

let rec loose_sort typ =
  match typ.ptyp_desc with
  | Ptyp_constr ({txt=Lident "int";_}, []) -> Int
  | Ptyp_constr ({txt=Lident "bool";_}, []) -> Bool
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

  let rec operand p env =
    let loc = here p in
    let unary op = advance p; op (operand p env) in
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
    | UIDENT "Option" ->
        advance p;
        expect p DOT ".";
        let member = identifier p in
        (match member, operand p env with
         | "is_some", (x, Option _) -> Is_some x, Bool
         | "get", (x, Option elt) -> Get x, elt
         | ("is_some" | "get"), _ -> error loc "expected option"
         | _ -> error loc "expected Option.is_some or Option.get")
    | UIDENT "Array" ->
        advance p;
        expect p DOT ".";
        expect p (LIDENT "length") "length";
        (match operand p env with
         | x, Array _ -> Length x, Int
         | _ -> error loc "expected array")
    | LIDENT _ ->
        let v = identifier p in
        (match List.assoc_opt v env with
         | Some s -> Var v, s
         | None -> error loc "unbound variable %s" v)
    | LPAREN ->
        advance p;
        let x = formula p env in expect p RPAREN ")"; x
    | _ -> error loc "expected an expression"

  and chain p env next operator =
    let rec loop a = match operator p.token with
      | None -> a
      | Some op -> advance p; loop (binary p op a (next p env))
    in loop (next p env)

  and product p env = chain p env operand (function
    | STAR -> Some Mul | INFIXOP3 "/" -> Some Div | INFIXOP3 "mod" -> Some Mod
    | _ -> None)

  and sum p env = chain p env product (function
    | PLUS -> Some Add | MINUS -> Some Sub | _ -> None)

  and comparison p env =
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
          let right = sum p env in
          let part = binary p op left right in
          let joined = match acc with None -> part | Some prev -> binary p And prev part in
          loop right (Some joined)
    in loop (sum p env) None

  and conjunction p env = chain p env comparison (function
    | AMPERAMPER -> Some And | _ -> None)

  and formula p env =
    let a = chain p env conjunction (function BARBAR -> Some Or | _ -> None) in
    if p.token = MINUSGREATER then (advance p; binary p Implies a (formula p env))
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
    let clause env =
      ensure_value_signature ();
      let loc = here p in
      advance p;
      match formula p env with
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
    let rec clauses needs pre post = match p.token with
      | LIDENT "needs" -> clauses (needs_clause needs) pre post
      | LIDENT "requires" -> clauses needs (clause args :: pre) post
      | LIDENT "ensures" -> clauses needs pre (clause ((result, returns)::args) :: post)
      | EOF when pre <> [] || post <> [] || needs <> None ->
          {name; args; result; returns; needs; requires=List.rev pre; ensures=List.rev post; loc}
      | _ -> error (here p) "expected needs, requires or ensures"
    in clauses None [] []
end

let parse ~filename source =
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
    in Ok (List.rev (List.fold_left attach [] comments))
  with
  | Invalid message -> Error message
  | (Syntaxerr.Error _ | Lexer.Error _ | Parser.Error) as exn ->
      Error (Format.asprintf "%a" Location.report_exception exn)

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
    | Is_some x -> add "(Option.is_some "; emit x; add ")"
    | Get x -> add "(Option.get "; emit x; add ")"
    | Bin (op, x, y) ->
        add "("; emit x; add " "; add (operator op); add " "; emit y; add ")"
  in
  let clause name clause = add name; emit clause.expr in
  add c.result; add " = "; add c.name;
  List.iter (fun (x, _) -> add " "; add x) c.args;
  Option.iter (fun (n : needs_clause) ->
    add " needs {";
    add (String.concat ", " (List.map capability_name n.caps));
    add "}") c.needs;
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

  (* Evaluate each operand exactly once. Detect overflow using the wrapped
     result and never execute a division that is undefined at machine width. *)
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

  let member module_name name value =
    let path = Option.get (Longident.unflatten ["Stdlib"; module_name; name]) in
    apply (Exp.ident (loc path)) [value]

  let condition names msg =
    let rec emit = function
      | Integer n -> int n
      | Boolean b -> bool b
      | Var name -> id (List.assoc name names)
      | Not x -> call "not" [emit x]
      | Neg x -> arithmetic msg Sub (int 0) (emit x)
      | Length x -> member "Array" "length" (emit x)
      | Is_some x -> member "Option" "is_some" (emit x)
      | Get x ->
          let v = id "__option" in
          let_in "__option" (emit x)
            (choose (member "Option" "is_some" v) (member "Option" "get" v)
               (violation (msg ^ " (Option.get None)")))
      | Bin (Implies, a, b) -> choose (emit a) (emit b) (bool true)
      | Bin ((Add | Sub | Mul | Div | Mod as op), a, b) -> arithmetic msg op (emit a) (emit b)
      | Bin (op, a, b) -> call (operator op) [emit a; emit b]
    in emit

  let export c =
    let args = List.mapi (fun i (name, _) -> name, "__arg" ^ string_of_int i) c.args in
    let result = "__result" in
    let check names kind (clause : clause) body =
      let p = clause.loc.loc_start in
      let msg = Printf.sprintf "%s:%d: %s %s" p.pos_fname p.pos_lnum c.name kind in
      with_default_loc {clause.loc with loc_ghost=true} (fun () ->
        choose (condition names msg clause.expr) body (violation msg))
    in
    with_default_loc {c.loc with loc_ghost=true} (fun () ->
      let params = List.map (fun (_, name) ->
        {pparam_loc = !default_loc; pparam_desc = Pparam_val (Nolabel,None,Pat.var (loc name))}) args in
      let invoke = apply (id "__original") (List.map (fun (_, name) -> id name) args) in
      let post = List.fold_right (check ((c.result, result)::args) "ensures") c.ensures (id result) in
      let body = List.fold_right (check args "requires") c.requires (let_in result invoke post) in
      let fn = Exp.function_ params None (Pfunction_body body) in
      Str.value Nonrecursive [Vb.mk (Pat.var (loc c.name)) (let_in "__original" (id c.name) fn)])
end

let instrument contracts ast =
  let checked = List.filter (fun c -> c.requires <> [] || c.ensures <> []) contracts in
  Ok (ast @ List.map Wrapper.export checked)
