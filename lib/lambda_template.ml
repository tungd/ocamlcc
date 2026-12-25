open Lambda

let node_limit = 256
let byte_limit = 8192
let version = "1"

exception Unsupported

let loc = Debuginfo.Scoped_location.Loc_unknown

(* Primitives without identifiers or descriptions. The position in this list
   is not part of the format, the name is. *)
let primitives =
  let array_kinds = [ "gen", Pgenarray; "addr", Paddrarray; "int", Pintarray; "float", Pfloatarray ] in
  let comparisons = [ "eq", Ceq; "ne", Cne; "lt", Clt; "le", Cle; "gt", Cgt; "ge", Cge ] in
  let float_comparisons =
    [ "eq", CFeq; "neq", CFneq; "lt", CFlt; "nlt", CFnlt; "gt", CFgt; "ngt", CFngt;
      "le", CFle; "nle", CFnle; "ge", CFge; "nge", CFnge ] in
  [ "neg", Pnegint; "add", Paddint; "sub", Psubint; "mul", Pmulint; "and", Pandint;
    "or", Porint; "xor", Pxorint; "shl", Plslint; "shr", Plsrint; "sar", Pasrint;
    "div", Pdivint Safe; "div-unsafe", Pdivint Unsafe; "mod", Pmodint Safe;
    "mod-unsafe", Pmodint Unsafe; "both", Psequand; "either", Psequor; "not", Pnot;
    "isint", Pisint; "isout", Pisout; "cmp-int", Pcompare_ints; "ignore", Pignore;
    "opaque", Popaque; "str-length", Pstringlength; "bytes-length", Pbyteslength;
    "str-get", Pstringrefs; "str-get-unsafe", Pstringrefu; "bytes-get", Pbytesrefs;
    "bytes-get-unsafe", Pbytesrefu; "bytes-set", Pbytessets; "bytes-set-unsafe", Pbytessetu;
    "bytes-of-string", Pbytes_of_string; "bytes-to-string", Pbytes_to_string;
    "fneg", Pnegfloat; "fabs", Pabsfloat; "fadd", Paddfloat; "fsub", Psubfloat;
    "fmul", Pmulfloat; "fdiv", Pdivfloat; "float-of-int", Pfloatofint; "int-of-float", Pintoffloat;
    "raise", Praise Raise_regular; "reraise", Praise Raise_reraise;
    "raise-notrace", Praise Raise_notrace;
    "store-init", Psetfield_computed (Pointer, Heap_initialization);
    "store", Psetfield_computed (Pointer, Assignment) ]
  @ List.map (fun (name, c) -> "icmp-" ^ name, Pintcomp c) comparisons
  @ List.map (fun (name, c) -> "fcmp-" ^ name, Pfloatcomp c) float_comparisons
  @ List.concat_map (fun (name, kind) ->
      [ "len-" ^ name, Parraylength kind; "get-" ^ name, Parrayrefs kind;
        "get-unsafe-" ^ name, Parrayrefu kind; "set-" ^ name, Parraysets kind;
        "set-unsafe-" ^ name, Parraysetu kind ]) array_kinds

let value_kinds = [ "v", Pgenval; "i", Pintval; "f", Pfloatval ]
let let_kinds = [ "strict", Strict; "alias", Alias; "opt", StrictOpt ]
let pointers = [ "i", Immediate; "p", Pointer ]
let mutabilities : (string * Asttypes.mutable_flag) list = [ "fixed", Immutable; "mut", Mutable ]
let directions : (string * Asttypes.direction_flag) list = [ "up", Upto; "down", Downto ]
let stores = [ "assign", Assignment; "init", Heap_initialization; "root", Root_initialization ]
let flags = [ "0", false; "1", true ]

let name_of table value =
  match List.find_opt (fun (_, v) -> v = value) table with
  | Some (name, _) -> name
  | None -> raise Unsupported

let value_of table name =
  match List.assoc_opt name table with Some v -> v | None -> raise Unsupported

(* Externals that [Anf] lowers without the declaration's native ABI. *)
let external_allowed name =
  Ccalls.is_known (Ccalls.canonical name) || name = "caml_array_make" || name = "caml_create_bytes"

let to_hex s =
  String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

let of_hex s =
  if String.length s land 1 = 1 then raise Unsupported;
  String.init (String.length s / 2) (fun i ->
    match int_of_string_opt ("0x" ^ String.sub s (2 * i) 2) with
    | Some n -> Char.chr n
    | None -> raise Unsupported)

module Scope = struct
  (* Innermost first. Positions stand for names in the text. *)
  type t = { vars : Ident.t list; exits : int list }

  let empty = { vars = []; exits = [] }
  let bind scope ids = { scope with vars = List.rev_append ids scope.vars }

  let index same value list =
    match List.find_index (same value) list with Some i -> i | None -> raise Unsupported
end

let encode (def : lfunction) =
  let nodes = ref node_limit in
  let buffer = Buffer.create 512 in
  let token s = Buffer.add_char buffer ','; Buffer.add_string buffer s in
  let number n = token (string_of_int n) in
  let kind k = token (match k with Pintval -> "i" | Pfloatval -> "f" | _ -> "v") in
  let list f items = number (List.length items); List.iter f items in
  let option f = function None -> token "0" | Some x -> token "1"; f x in
  let variable scope id = number (Scope.index Ident.same id scope.Scope.vars) in
  let rec constant = function
    | Const_int n -> token "int"; number n
    | Const_char c -> token "char"; number (Char.code c)
    | Const_immstring s -> token "string"; token (to_hex s)
    | Const_float s -> token "float"; token (to_hex s)
    | Const_block (tag, fields) -> token "block"; number tag; list constant fields
    | _ -> raise Unsupported
  in
  let rec term scope expr =
    decr nodes;
    if !nodes < 0 || Buffer.length buffer > byte_limit then raise Unsupported;
    let sub = term scope in
    match expr with
    | Lvar id -> token "var"; variable scope id
    | Lmutvar id -> token "mutvar"; variable scope id
    | Lconst c -> token "const"; constant c
    | Lapply { ap_func; ap_args; ap_inlined; _ } ->
        token "apply"; token (name_of flags (ap_inlined = Never_inline)); sub ap_func; list sub ap_args
    | Lfunction def -> token "fun"; func scope def
    | Llet (mode, k, id, rhs, body) ->
        token "let"; token (name_of let_kinds mode); kind k; sub rhs; term (Scope.bind scope [id]) body
    | Lmutlet (k, id, rhs, body) ->
        token "mutlet"; kind k; sub rhs; term (Scope.bind scope [id]) body
    | Lletrec (group, body) ->
        let inner = Scope.bind scope (List.map (fun rb -> rb.id) group) in
        token "letrec"; list (fun rb -> func inner rb.def) group; term inner body
    | Lprim (p, args, _) -> token "prim"; primitive p; list sub args
    | Lswitch (arg, sw, _) ->
        let arm (n, body) = number n; sub body in
        token "switch"; sub arg; number sw.sw_numconsts; list arm sw.sw_consts;
        number sw.sw_numblocks; list arm sw.sw_blocks; option sub sw.sw_failaction
    | Lstaticraise (exit, args) ->
        token "exit"; number (Scope.index Int.equal exit scope.exits); list sub args
    | Lstaticcatch (body, (exit, params), handler) ->
        token "catch"; list (fun (_, k) -> kind k) params;
        term { scope with exits = exit :: scope.exits } body;
        term (Scope.bind scope (List.map fst params)) handler
    | Ltrywith (body, id, handler) ->
        token "try"; sub body; term (Scope.bind scope [id]) handler
    | Lifthenelse (test, yes, no) -> token "if"; sub test; sub yes; sub no
    | Lsequence (first, next) -> token "seq"; sub first; sub next
    | Lwhile (test, body) -> token "while"; sub test; sub body
    | Lfor (id, first, last, direction, body) ->
        token "for"; token (name_of directions direction); sub first; sub last;
        term (Scope.bind scope [id]) body
    | Lassign (id, rhs) -> token "assign"; variable scope id; sub rhs
    | Lstringswitch _ | Lsend _ | Levent _ | Lifused _ -> raise Unsupported
  and func scope (def : lfunction) =
    if def.kind <> Curried || def.attr.is_a_functor then raise Unsupported;
    token (name_of flags (def.attr.inline = Never_inline));
    kind def.return; list (fun (_, k) -> kind k) def.params;
    term (Scope.bind scope (List.map fst def.params)) def.body
  and primitive = function
    | Pgetglobal id -> token "global"; token (to_hex (Ident.name id))
    | Pfield (i, p, m) ->
        token "field"; number i; token (name_of pointers p); token (name_of mutabilities m)
    | Psetfield (i, p, init) ->
        token "set-field"; number i; token (name_of pointers p); token (name_of stores init)
    | Pmakeblock (tag, m, _) -> token "make"; number tag; token (name_of mutabilities m)
    | Poffsetint n -> token "offset"; number n
    | Poffsetref n -> token "offset-ref"; number n
    | Pccall { prim_name; prim_arity; prim_alloc; _ } when external_allowed prim_name ->
        token "external"; token prim_name; number prim_arity; token (name_of flags prim_alloc)
    | p -> token (name_of primitives p)
  in
  try
    Buffer.add_string buffer version;
    func Scope.empty def;
    if Buffer.length buffer <= byte_limit then Some (Buffer.contents buffer) else None
  with Unsupported -> None

let decode ~arity payload =
  let tokens = ref (String.split_on_char ',' payload) in
  let nodes = ref node_limit in
  let token () = match !tokens with
    | first :: rest -> tokens := rest; first
    | [] -> raise Unsupported in
  let number () = match int_of_string_opt (token ()) with Some n -> n | None -> raise Unsupported in
  let count () =
    let n = number () in
    if n < 0 || n > byte_limit then raise Unsupported;
    n in
  let choice table = value_of table (token ()) in
  (* Evaluation order matters here: the tokens are consumed left to right. *)
  let list f =
    let rec go n acc = if n = 0 then List.rev acc else let x = f () in go (n - 1) (x :: acc) in
    go (count ()) [] in
  let kind () = choice value_kinds in
  let variable scope = match List.nth_opt scope.Scope.vars (count ()) with
    | Some id -> id
    | None -> raise Unsupported in
  let next_exit = ref 0 in
  let local () = Ident.create_local "template" in
  let binders () = List.map (fun k -> local (), k) (list kind) in
  let rec constant () = match token () with
    | "int" -> Const_int (number ())
    | "char" -> Const_char (Char.chr (number ()))
    | "string" -> Const_immstring (of_hex (token ()))
    | "float" -> Const_float (of_hex (token ()))
    | "block" -> let tag = count () in Const_block (tag, list constant)
    | _ -> raise Unsupported
  in
  let rec term scope =
    decr nodes;
    if !nodes < 0 then raise Unsupported;
    let sub () = term scope in
    match token () with
    | "var" -> Lvar (variable scope)
    | "mutvar" -> Lmutvar (variable scope)
    | "const" -> Lconst (constant ())
    | "apply" ->
        let never = choice flags in
        let ap_func = sub () in
        let ap_args = list sub in
        Lapply { ap_func; ap_args; ap_loc = loc; ap_tailcall = Default_tailcall;
                 ap_inlined = (if never then Never_inline else Default_inline);
                 ap_specialised = Default_specialise }
    | "fun" -> Lfunction (func scope)
    | "let" ->
        let mode = choice let_kinds in
        let k = kind () in
        let rhs = sub () in
        let id = local () in
        Llet (mode, k, id, rhs, term (Scope.bind scope [id]))
    | "mutlet" ->
        let k = kind () in
        let rhs = sub () in
        let id = local () in
        Lmutlet (k, id, rhs, term (Scope.bind scope [id]))
    | "letrec" ->
        let ids = List.init (count ()) (fun _ -> local ()) in
        let inner = Scope.bind scope ids in
        let group = List.fold_left (fun group id -> { id; def = func inner } :: group) [] ids in
        Lletrec (List.rev group, term inner)
    | "prim" ->
        let p = primitive () in
        let args = list sub in
        Lprim (p, args, loc)
    | "switch" ->
        let arm () = let n = count () in n, sub () in
        let arg = sub () in
        let sw_numconsts = count () in
        let sw_consts = list arm in
        let sw_numblocks = count () in
        let sw_blocks = list arm in
        let sw_failaction = if choice flags then Some (sub ()) else None in
        Lswitch (arg, { sw_numconsts; sw_consts; sw_numblocks; sw_blocks; sw_failaction }, loc)
    | "exit" ->
        let exit = match List.nth_opt scope.exits (count ()) with
          | Some exit -> exit
          | None -> raise Unsupported in
        Lstaticraise (exit, list sub)
    | "catch" ->
        let params = binders () in
        incr next_exit;
        let exit = !next_exit in
        let body = term { scope with exits = exit :: scope.exits } in
        Lstaticcatch (body, (exit, params), term (Scope.bind scope (List.map fst params)))
    | "try" ->
        let body = sub () in
        let id = local () in
        Ltrywith (body, id, term (Scope.bind scope [id]))
    | "if" ->
        let test = sub () in
        let yes = sub () in
        Lifthenelse (test, yes, sub ())
    | "seq" -> let first = sub () in Lsequence (first, sub ())
    | "while" -> let test = sub () in Lwhile (test, sub ())
    | "for" ->
        let direction = choice directions in
        let first = sub () in
        let last = sub () in
        let id = local () in
        Lfor (id, first, last, direction, term (Scope.bind scope [id]))
    | "assign" -> let id = variable scope in Lassign (id, sub ())
    | _ -> raise Unsupported
  and func scope =
    let never = choice flags in
    let return = kind () in
    let params = binders () in
    let body = term (Scope.bind scope (List.map fst params)) in
    let attr = if never then { default_function_attribute with inline = Never_inline }
      else default_function_attribute in
    lfunction' ~kind:Curried ~params ~return ~body ~attr ~loc
  and primitive () = match token () with
    | "global" ->
        let name = of_hex (token ()) in
        if name = "" then raise Unsupported;
        Pgetglobal (Ident.create_persistent name)
    | "field" ->
        let i = count () in
        let p = choice pointers in
        Pfield (i, p, choice mutabilities)
    | "set-field" ->
        let i = count () in
        let p = choice pointers in
        Psetfield (i, p, choice stores)
    | "make" -> let tag = count () in Pmakeblock (tag, choice mutabilities, None)
    | "offset" -> Poffsetint (number ())
    | "offset-ref" -> Poffsetref (number ())
    | "external" ->
        let name = token () in
        if not (external_allowed name) then raise Unsupported;
        let arity = count () in
        Pccall (Primitive.simple ~name ~arity ~alloc:(choice flags))
    | name -> value_of primitives name
  in
  try
    if String.length payload > byte_limit || token () <> version then raise Unsupported;
    let def = func Scope.empty in
    if !tokens <> [] || List.length def.params <> arity then raise Unsupported;
    Some def
  with Unsupported | Invalid_argument _ -> None

(* Whether a function calls one of its parameters, or passes one on to a
   function of the same unit that does. *)
let calls_parameter definitions id =
  let exception Found in
  let rec check seen id (def : lfunction) =
    let seen = Ident.Set.add id seen in
    let rec visit params = function
      | Lapply { ap_func = Lvar f; _ } when Ident.Set.mem f params -> raise_notrace Found
      | Lapply { ap_func = Lvar f; ap_args; _ } ->
          let passes = List.exists (function Lvar id -> Ident.Set.mem id params | _ -> false) ap_args in
          if passes && not (Ident.Set.mem f seen) then
            Option.iter (check seen f) (Ident.Map.find_opt f definitions);
          List.iter (visit params) ap_args
      | Lfunction def -> func params def
      | Lletrec (group, body) -> List.iter (fun rb -> func params rb.def) group; visit params body
      | expr -> iter_head_constructor (visit params) expr
    and func params (def : lfunction) =
      visit (List.fold_left (fun set (id, _) -> Ident.Set.add id set) params def.params) def.body
    in
    func Ident.Set.empty def
  in
  match Option.iter (check Ident.Set.empty id) (Ident.Map.find_opt id definitions) with
  | () -> false
  | exception Found -> true

let create ~unit_id ~exported ~definitions id =
  let sibling id = List.find_opt (fun (_, other) -> Ident.same id other) exported in
  let read path =
    List.fold_left (fun owner slot -> Lprim (Pfield (slot, Pointer, Immutable), [owner], loc))
      (Lprim (Pgetglobal unit_id, [], loc)) path in
  (* The definitions to copy, and the exported functions to read. *)
  let rec collect (group, globals) wanted =
    match Ident.Map.find_opt wanted definitions with
    | None -> raise_notrace Unsupported
    | Some (def : lfunction) ->
        if def.kind <> Curried || def.attr.is_a_functor then raise_notrace Unsupported;
        Ident.Set.fold (fun used (group, globals) ->
          if Ident.Map.mem used group then group, globals
          else match sibling used with
            | Some (path, _) when not (Ident.same used id) -> group, Ident.Map.add used (read path) globals
            | _ -> collect (group, globals) used)
          (free_variables (Lfunction def)) (Ident.Map.add wanted def group, globals)
  in
  if not (calls_parameter definitions id) then None
  else try
    let group, globals = collect (Ident.Map.empty, Ident.Map.empty) id in
    let entry = Ident.Map.find id group in
    if entry.attr.inline = Never_inline then raise_notrace Unsupported;
    let rec link = function
      | Lvar id as expr -> Option.value ~default:expr (Ident.Map.find_opt id globals)
      | expr -> shallow_map link expr in
    let group = Ident.Map.map (map_lfunction link) group in
    let entry = map_lfunction link entry in
    let recursive = Ident.Map.exists (fun _ def ->
      Ident.Set.mem id (free_variables (Lfunction def))) group in
    let members = if recursive then group else Ident.Map.remove id group in
    let bindings = List.map (fun (id, def) -> { id; def }) (Ident.Map.bindings members) in
    let template =
      if bindings = [] then entry
      else if not recursive then map_lfunction (fun body -> Lletrec (bindings, body)) entry
      else
        let params = List.map (fun (id, k) -> Ident.rename id, k) entry.params in
        let call = Lapply { ap_func = Lvar id; ap_args = List.map (fun (id, _) -> Lvar id) params;
          ap_loc = loc; ap_tailcall = Default_tailcall; ap_inlined = Default_inline;
          ap_specialised = Default_specialise } in
        lfunction' ~kind:Curried ~params ~return:entry.return ~body:(Lletrec (bindings, call))
          ~attr:default_function_attribute ~loc in
    (* Go through the text form, so that callers see the same body whether
       they are compiled in this process or from the archive. *)
    let open Sys_util.Option_syntax in
    let* text = encode template in
    decode ~arity:(List.length template.params) text
  with Unsupported -> None
