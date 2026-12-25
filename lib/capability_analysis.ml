open Typedtree

type unknown_edge = {
  reason : string;
  path : string list;
}

type summary = {
  capabilities : (Contracts.capability * string list) list;
  unknowns : unknown_edge list;
  assumptions : string list;
}

type abs_val =
  | Never  (* The expression does not return. *)
  | Non_fun  (* No callable target is known. Calling this is unresolved. *)
  | Suspended of int  (* A lazy value whose body is this node. *)
  | Node_ref of { id : int; remaining : int; captured : abs_val list }
  (* [arity] counts the arrows of the declared type. *)
  | Sym_ref of { canonical : string; display : string; arity : int; captured : abs_val list }
  | Prim_ref of { display : string; prim : string; remaining : int; captured : abs_val list }
  | Param of { id : Ident.t option; name : string }
  | Unknown_callable of string
  | Multi of abs_val list

type edge =
  | Node_edge of int * abs_val list option
  | Sym_edge of { canonical : string; display : string; arity : int; args : abs_val list option }

(* Two parameters can share a name. Supplying one callback must not
   discharge the other, so the key also identifies the binding. Pattern
   variables have no caller that could supply them. *)
let callback_reason id name =
  Printf.sprintf "opaque callback %s\000%s" name
    (Option.fold ~none:"" ~some:Ident.unique_name id)

let public_reason reason =
  match String.index_opt reason '\000' with
  | Some i -> String.sub reason 0 i
  | None -> reason

let rec declared_arity ty =
  match Types.get_desc ty with
  | Tarrow (_, _, result, _) -> 1 + declared_arity result
  | _ -> 0

module CapMap = Map.Make (struct
  type t = Contracts.capability
  let compare = Contracts.compare_capability
end)

module StrMap = Map.Make (String)
module StrSet = Set.Make (String)

type node = {
  id : int;
  canonical : string;
  display : string;
  public : bool;
  arity : int;
  mutable param_ids : (Ident.t option * string) list;
  (* Parameters called in this body, with the number of arguments. *)
  mutable direct_invoked : (Ident.t option * string * int) list;
  mutable direct_caps : string list CapMap.t;
  mutable direct_unknowns : unknown_edge list;
  mutable direct_prims : StrSet.t;
  mutable edges : edge list;
  mutable alias : abs_val option;
  mutable return_val : abs_val;
}

type t = {
  mutable next_id : int;
  nodes : (int, node) Hashtbl.t;
  by_ident : (Ident.t, int) Hashtbl.t;
  by_symbol : (string, int) Hashtbl.t;
  imports : (string, string * summary) Hashtbl.t;
  module_members : (Ident.t, (string, abs_val) Hashtbl.t) Hashtbl.t;
  module_inits : (string, int) Hashtbl.t;
}

type results = {
  summaries : (string, summary) Hashtbl.t;
  inits : (string, summary) Hashtbl.t;
  prims : (string, string list) Hashtbl.t;
  fingerprints : (string, string) Hashtbl.t;
}

let normalize_stdlib_unit unit_name =
  let prefix = "Stdlib__" in
  if String.starts_with ~prefix unit_name then
    let len = String.length prefix in
    String.sub unit_name len (String.length unit_name - len)
  else unit_name

let display_of_parts id parts =
  String.concat "." (normalize_stdlib_unit (Ident.name id) :: parts)

let canonical_of_parts id parts =
  String.concat "." (Ident.name id :: parts)

module Seed = struct
  type outcome =
    | Cap of Contracts.capability
    | Pure
    | Unknown of string

  let table_of pairs =
    let h = Hashtbl.create (List.length pairs) in
    List.iter (fun (k, v) -> Hashtbl.replace h k v) pairs;
    h

  let prim_table =
    let fs =
      [ "caml_sys_file_exists"; "caml_sys_is_directory"; "caml_sys_is_regular_file";
        "caml_sys_open"; "caml_sys_close"; "caml_sys_remove"; "caml_sys_rename";
        "caml_sys_chdir"; "caml_sys_mkdir"; "caml_sys_rmdir"; "caml_sys_getcwd";
        "caml_sys_read_directory";
        "caml_ml_open_descriptor_in"; "caml_ml_open_descriptor_out";
        "caml_ml_close_channel";
        "arc_unix_openfile"; "arc_unix_stat"; "arc_unix_fstat"; "arc_unix_utimes";
        "arc_unix_chmod"; "arc_unix_fchmod"; "arc_unix_mkdir"; "arc_unix_rmdir";
        "arc_unix_unlink"; "arc_unix_rename"; "arc_unix_lseek"; "arc_unix_ftruncate";
        "arc_unix_fsync"; "arc_unix_lockf"; "arc_unix_symlink"; "arc_unix_readlink";
        "arc_unix_link"; "arc_unix_link_follow"; "arc_unix_chdir"; "arc_unix_getcwd";
        "arc_unix_opendir"; "arc_unix_readdir"; "arc_unix_rewinddir";
        "arc_unix_closedir";
        "unix_openfile"; "unix_stat"; "unix_lstat"; "unix_fstat"; "unix_unlink";
        "unix_rename"; "unix_mkdir"; "unix_rmdir"; "unix_chdir"; "unix_getcwd";
        "unix_opendir"; "unix_readdir"; "unix_closedir"; "unix_chmod";
        "unix_access"; "unix_symlink"; "unix_readlink" ]
      |> List.map (fun p -> p, Cap Contracts.Filesystem)
    in
    let clock =
      [ "caml_sys_time"; "caml_sys_time_include_children";
        "arc_unix_gettimeofday"; "arc_unix_localtime"; "arc_unix_mktime";
        "arc_unix_gmtime"; "arc_unix_time"; "arc_unix_sleep"; "arc_unix_sleepf";
        "arc_unix_nanosleep";
        "unix_gettimeofday"; "unix_time"; "unix_sleep"; "unix_sleepf";
        "unix_localtime"; "unix_gmtime"; "unix_mktime" ]
      |> List.map (fun p -> p, Cap Contracts.Clock)
    in
    let net =
      [ "arc_unix_socket"; "arc_unix_socketpair"; "arc_unix_bind";
        "arc_unix_connect"; "arc_unix_listen"; "arc_unix_accept";
        "arc_unix_socket_name"; "arc_unix_shutdown";
        "arc_unix_setsockopt_bool"; "arc_unix_setsockopt_int";
        "arc_unix_setsockopt_timeout"; "arc_unix_gethostname";
        "arc_unix_getaddrinfo"; "arc_unix_getnameinfo";
        "arc_unix_send"; "arc_unix_recv"; "arc_unix_sendto"; "arc_unix_recvfrom";
        "unix_socket"; "unix_socketpair"; "unix_bind"; "unix_connect";
        "unix_listen"; "unix_accept"; "unix_shutdown"; "unix_gethostname";
        "unix_getaddrinfo"; "unix_getnameinfo"; "unix_send"; "unix_recv";
        "unix_sendto"; "unix_recvfrom" ]
      |> List.map (fun p -> p, Cap Contracts.Network)
    in
    let pure =
      [ "caml_equal"; "caml_notequal"; "caml_lessthan"; "caml_lessequal";
        "caml_greaterthan"; "caml_greaterequal"; "caml_compare";
        "caml_int_compare"; "caml_string_compare"; "caml_bytes_compare";
        "caml_string_equal"; "caml_bytes_equal"; "caml_float_compare";
        "caml_create_bytes"; "caml_create_string"; "caml_blit_bytes";
        "caml_blit_string"; "caml_fill_bytes";
        "caml_bytes_of_string"; "caml_string_of_bytes";
        "caml_format_int"; "caml_format_float"; "caml_int_of_string";
        "caml_float_of_string"; "caml_int64_of_string"; "caml_int32_of_string";
        "caml_nativeint_of_string"; "caml_int64_format"; "caml_int32_format";
        "caml_hash"; "caml_hash_exn";
        "caml_array_concat"; "caml_array_sub"; "caml_array_blit";
        "caml_make_vect"; "caml_obj_tag"; "caml_obj_size"; "caml_obj_dup";
        "caml_obj_field"; "caml_obj_set_field";
        "caml_int_of_float"; "caml_float_of_int";
        "caml_add_float"; "caml_sub_float"; "caml_mul_float"; "caml_div_float";
        "caml_neg_float"; "caml_abs_float"; "caml_sqrt_float"; "caml_power_float";
        "caml_exp_float"; "caml_log_float"; "caml_sin_float"; "caml_cos_float";
        "caml_tan_float"; "caml_floor_float"; "caml_ceil_float";
        "caml_fmod_float"; "caml_copysign_float"; "caml_classify_float";
        "caml_sys_const_word_size"; "caml_sys_const_int_size";
        "caml_sys_const_big_endian"; "caml_sys_const_backend_type";
        "caml_sys_const_ostype_unix"; "caml_sys_const_ostype_win32";
        "caml_sys_const_ostype_cygwin"; "caml_sys_const_max_wosize";
        "caml_fresh_oo_id" ]
      |> List.map (fun p -> p, Pure)
    in
    table_of (fs @ clock @ net @ pure)

  (* These run code chosen by their arguments. *)
  let control_prims =
    [ "%perform"; "%reperform"; "%resume"; "%apply"; "%revapply"; "%lazy_force" ]

  let classify_primitive name =
    match Hashtbl.find_opt prim_table name with
    | Some outcome -> outcome
    | None ->
        if String.length name > 0 && name.[0] = '%'
           && not (List.mem name control_prims)
        then Pure
        else Unknown ("unmodeled primitive " ^ name)

  let ext_table =
    let fs =
      [ "Stdlib.open_in"; "Stdlib.open_in_bin"; "Stdlib.open_in_gen";
        "Stdlib.open_out"; "Stdlib.open_out_bin"; "Stdlib.open_out_gen";
        "Stdlib.close_in"; "Stdlib.close_in_noerr";
        "Stdlib.close_out"; "Stdlib.close_out_noerr";
        "Stdlib__In_channel.open_text"; "Stdlib__In_channel.open_bin";
        "Stdlib__In_channel.open_gen";
        "Stdlib__Out_channel.open_text"; "Stdlib__Out_channel.open_bin";
        "Stdlib__Out_channel.open_gen";
        "Stdlib__Sys.file_exists"; "Stdlib__Sys.is_directory";
        "Stdlib__Sys.is_regular_file"; "Stdlib__Sys.remove";
        "Stdlib__Sys.rename"; "Stdlib__Sys.chdir"; "Stdlib__Sys.mkdir";
        "Stdlib__Sys.rmdir"; "Stdlib__Sys.getcwd"; "Stdlib__Sys.readdir";
        "Stdlib__Filename.temp_file"; "Stdlib__Filename.open_temp_file";
        "Stdlib__Filename.temp_dir" ]
      |> List.map (fun s -> s, Cap Contracts.Filesystem)
    in
    let clock =
      [ "Stdlib__Sys.time" ]
      |> List.map (fun s -> s, Cap Contracts.Clock)
    in
    let pure =
      [ "Stdlib.raise"; "Stdlib.raise_notrace"; "Stdlib.invalid_arg";
        "Stdlib.failwith"; "Stdlib.ignore"; "Stdlib.fst"; "Stdlib.snd";
        "Stdlib.abs"; "Stdlib.min"; "Stdlib.max"; "Stdlib.lnot";
        "Stdlib.succ"; "Stdlib.pred"; "Stdlib.not";
        "Stdlib.string_of_int"; "Stdlib.int_of_string";
        "Stdlib.int_of_string_opt"; "Stdlib.string_of_bool";
        "Stdlib.bool_of_string"; "Stdlib.bool_of_string_opt";
        "Stdlib.string_of_float"; "Stdlib.float_of_string";
        "Stdlib.float_of_string_opt";
        "Stdlib.char_of_int"; "Stdlib.int_of_char";
        "Stdlib.ref"; "Stdlib.incr"; "Stdlib.decr";
        "Stdlib__Option.is_none"; "Stdlib__Option.is_some";
        "Stdlib__Option.value"; "Stdlib__Option.get";
        "Stdlib__Option.some";
        "Stdlib__Int.add"; "Stdlib__Int.sub"; "Stdlib__Int.mul";
        "Stdlib__Int.div"; "Stdlib__Int.rem"; "Stdlib__Int.succ";
        "Stdlib__Int.pred"; "Stdlib__Int.abs"; "Stdlib__Int.max";
        "Stdlib__Int.min"; "Stdlib__Int.equal"; "Stdlib__Int.compare";
        "Stdlib__Int.to_string"; "Stdlib__Int.of_string";
        "Stdlib__Bool.not"; "Stdlib__Bool.equal"; "Stdlib__Bool.compare";
        "Stdlib__Bool.to_int"; "Stdlib__Bool.to_string";
        "Stdlib__Char.code"; "Stdlib__Char.chr"; "Stdlib__Char.escaped";
        "Stdlib__Char.lowercase_ascii"; "Stdlib__Char.uppercase_ascii";
        "Stdlib__Char.equal"; "Stdlib__Char.compare";
        "Stdlib__String.length"; "Stdlib__String.get"; "Stdlib__String.sub";
        "Stdlib__String.cat"; "Stdlib__String.concat";
        "Stdlib__String.starts_with"; "Stdlib__String.ends_with";
        "Stdlib__String.trim"; "Stdlib__String.equal";
        "Stdlib__String.compare"; "Stdlib__String.split_on_char";
        "Stdlib__String.index_opt"; "Stdlib__String.rindex_opt";
        "Stdlib__List.length"; "Stdlib__List.hd"; "Stdlib__List.tl";
        "Stdlib__List.nth"; "Stdlib__List.nth_opt"; "Stdlib__List.rev";
        "Stdlib__List.append"; "Stdlib__List.rev_append";
        "Stdlib__List.concat"; "Stdlib__List.flatten"; "Stdlib__List.mem";
        "Stdlib__List.memq"; "Stdlib__List.assoc"; "Stdlib__List.assoc_opt";
        "Stdlib__List.mem_assoc"; "Stdlib__List.combine"; "Stdlib__List.split";
        "Stdlib__Array.length"; "Stdlib__Array.get"; "Stdlib__Array.set";
        "Stdlib__Array.make"; "Stdlib__Array.sub"; "Stdlib__Array.copy";
        "Stdlib__Array.append"; "Stdlib__Array.concat";
        "Stdlib__Array.to_list"; "Stdlib__Array.of_list";
        "Stdlib__Fun.id"; "Stdlib__Fun.const" ]
      |> List.map (fun s -> s, Pure)
    in
    table_of (fs @ clock @ pure)

  let classify_external canonical display =
    match Hashtbl.find_opt ext_table canonical with
    | Some outcome -> outcome
    | None -> Unknown ("unmodeled external " ^ display)
end

let create () =
  { next_id = 0;
    nodes = Hashtbl.create 64;
    by_ident = Hashtbl.create 64;
    by_symbol = Hashtbl.create 64;
    imports = Hashtbl.create 32;
    module_members = Hashtbl.create 32;
    module_inits = Hashtbl.create 16 }

let add_import t ~canonical ~display summary =
  Hashtbl.replace t.imports canonical (display, summary)

let new_node t ~canonical ~display ~public ~arity =
  let id = t.next_id in
  t.next_id <- id + 1;
  let node =
    { id; canonical; display; public; arity;
      param_ids = [];
      direct_invoked = [];
      direct_caps = CapMap.empty;
      direct_unknowns = [];
      direct_prims = StrSet.empty;
      edges = [];
      alias = None;
      return_val = Non_fun }
  in
  Hashtbl.replace t.nodes id node;
  node

let record_prim_name node prim =
  if String.length prim > 0 && prim.[0] <> '%' then
    node.direct_prims <- StrSet.add prim node.direct_prims

let add_cap node cap path =
  node.direct_caps <-
    CapMap.update cap (function
      | None -> Some path
      | Some prev ->
          if List.length path < List.length prev
             || (List.length path = List.length prev && compare path prev < 0)
          then Some path else Some prev) node.direct_caps

let add_unknown node reason path =
  if not (List.exists (fun u -> u.reason = reason && u.path = path) node.direct_unknowns) then
    node.direct_unknowns <- {reason; path} :: node.direct_unknowns

let add_edge node edge =
  if not (List.mem edge node.edges) then
    node.edges <- edge :: node.edges

let rec join_vals a b =
  match a, b with
  | Never, x | x, Never -> x
  | Multi xs, y | y, Multi xs -> List.fold_left add_target y xs
  | x, y -> add_target x y

and add_target v x =
  match v, x with
  | _, Multi _ -> join_vals x v
  | Multi xs, _ -> if List.mem x xs then v else Multi (x :: xs)
  | _ -> if v = x then v else Multi [v; x]

let rec bind_pattern : type k. abs_val Ident.Map.t -> k general_pattern -> abs_val -> abs_val Ident.Map.t =
  fun env p v ->
  match p.pat_desc with
  | Tpat_var (id, _, _) -> Ident.Map.add id v env
  | Tpat_alias (sub, id, _, _, _) -> bind_pattern (Ident.Map.add id v env) sub v
  | Tpat_value sub -> bind_pattern env (sub :> pattern) v
  | _ ->
      let names = pat_bound_idents p in
      List.fold_left (fun env id -> Ident.Map.add id (Param { id = None; name = Ident.name id }) env) env names

let forces_lazy pat =
  exists_general_pattern
    { f = (fun (type k) (p : k general_pattern) ->
        match p.pat_desc with Tpat_lazy _ -> true | _ -> false) } pat

let function_arity params body =
  List.length params + match body with Tfunction_body _ -> 0 | Tfunction_cases _ -> 1

let analyze_structure t ~modname structure =
  let register_ident id node =
    Hashtbl.replace t.by_ident id node.id;
    Hashtbl.replace t.by_symbol node.canonical node.id
  in
  let resolve_module_member id parts =
    match parts, Hashtbl.find_opt t.module_members id with
    | [member], Some table -> Hashtbl.find_opt table member
    | _ -> None
  in
  let bind : type k. node -> abs_val Ident.Map.t -> k general_pattern -> abs_val -> abs_val Ident.Map.t =
    fun current env pat v ->
    if forces_lazy pat then add_unknown current "unresolved lazy force" [];
    bind_pattern env pat v
  in
  let rec analyze_expr current env e =
    match e.exp_desc with
    | Texp_ident (path, _lid, desc) ->
        let normalized = Env.normalize_value_path None e.exp_env path in
        (match desc.val_kind with
         | Val_prim prim ->
             let display = match Path.flatten normalized with
               | `Ok (id, parts) -> display_of_parts id parts
               | `Contains_apply -> prim.prim_name
             in
             Prim_ref { display; prim = prim.prim_name; remaining = max 1 prim.prim_arity; captured = [] }
         | Val_reg | Val_anc _ ->
             (match normalized with
              | Path.Pident id ->
                  (match Ident.Map.find_opt id env with
                   | Some v -> v
                   | None ->
                       match Hashtbl.find_opt t.by_ident id with
                       | Some node_id ->
                           let n = Hashtbl.find t.nodes node_id in
                           if n.arity > 0 then Node_ref { id = node_id; remaining = n.arity; captured = [] }
                           else Option.value n.alias ~default:Non_fun
                       | None -> Non_fun)
              | _ ->
                  (match Path.flatten normalized with
                   | `Contains_apply -> Unknown_callable "functor application"
                   | `Ok (id, parts) ->
                       if Ident.persistent id then
                         let canonical = canonical_of_parts id parts in
                         let display = display_of_parts id parts in
                         Sym_ref { canonical; display; arity = declared_arity desc.val_type; captured = [] }
                       else
                         match resolve_module_member id parts with
                         | Some v -> v
                         | None -> Unknown_callable (display_of_parts id parts)))
         | Val_ivar _ | Val_self _ -> Unknown_callable "object method")
    | Texp_constant _ -> Non_fun
    | Texp_tuple el ->
        List.iter (fun (_, x) -> ignore (analyze_expr current env x)) el;
        Non_fun
    | Texp_construct (_, _, args) ->
        List.iter (fun x -> ignore (analyze_expr current env x)) args;
        Non_fun
    | Texp_variant (_, arg) ->
        Option.iter (fun x -> ignore (analyze_expr current env x)) arg;
        Non_fun
    | Texp_record { fields; extended_expression; _ } ->
        Option.iter (fun x -> ignore (analyze_expr current env x)) extended_expression;
        Array.iter (function
          | _, Overridden (_, x) -> ignore (analyze_expr current env x)
          | _, Kept _ -> ()) fields;
        Non_fun
    | Texp_atomic_loc (x, _, _) | Texp_field (x, _, _) ->
        ignore (analyze_expr current env x);
        Non_fun
    | Texp_setfield (a, _, _, b) ->
        ignore (analyze_expr current env a);
        ignore (analyze_expr current env b);
        Non_fun
    | Texp_array (_, el) ->
        List.iter (fun x -> ignore (analyze_expr current env x)) el;
        Non_fun
    | Texp_ifthenelse (c, yes, no) ->
        ignore (analyze_expr current env c);
        let y = analyze_expr current env yes in
        (match no with
         | None -> Non_fun
         | Some n -> join_vals y (analyze_expr current env n))
    | Texp_sequence (a, b) ->
        ignore (analyze_expr current env a);
        analyze_expr current env b
    | Texp_while (cond, body) ->
        ignore (analyze_expr current env cond);
        ignore (analyze_expr current env body);
        Non_fun
    | Texp_for (_, _, lo, hi, _, body) ->
        ignore (analyze_expr current env lo);
        ignore (analyze_expr current env hi);
        ignore (analyze_expr current env body);
        Non_fun
    | Texp_assert ({ exp_desc = Texp_construct (_, { cstr_name = "false"; _ }, []); _ }, _) -> Never
    | Texp_assert (cond, _) ->
        ignore (analyze_expr current env cond);
        Non_fun
    | Texp_lazy x ->
        (* Creating the value runs nothing. Forcing it runs this node. *)
        let node = new_node t ~canonical:(Printf.sprintf "%s.<lazy#%d>" current.canonical t.next_id)
          ~display:(if current.display = "" then "<lazy>" else current.display)
          ~public:false ~arity:0 in
        node.return_val <- analyze_expr node env x;
        Suspended node.id
    | Texp_match (scrutinee, comp_cases, val_cases, _) ->
        ignore (analyze_expr current env scrutinee);
        let step_case : type k. k case -> abs_val -> abs_val = fun case acc ->
          let env' = bind current env case.c_lhs Non_fun in
          Option.iter (fun g -> ignore (analyze_expr current env' g)) case.c_guard;
          join_vals acc (analyze_expr current env' case.c_rhs)
        in
        let acc = List.fold_left (fun a c -> step_case c a) Never comp_cases in
        List.fold_left (fun a c -> step_case c a) acc val_cases
    | Texp_try (body, val_cases, eff_cases) ->
        let step_case case acc =
          let env' = bind current env case.c_lhs Non_fun in
          Option.iter (fun g -> ignore (analyze_expr current env' g)) case.c_guard;
          join_vals acc (analyze_expr current env' case.c_rhs)
        in
        let body_val = analyze_expr current env body in
        let acc = List.fold_left (fun a c -> step_case c a) body_val val_cases in
        List.fold_left (fun a c -> step_case c a) acc eff_cases
    | Texp_let (Nonrecursive, bindings, body) ->
        let env' =
          List.fold_left (fun env vb ->
            let v = analyze_binding current env ~prefix:current.canonical vb in
            bind current env vb.vb_pat v) env bindings
        in
        analyze_expr current env' body
    | Texp_let (Recursive, bindings, body) ->
        let env' = analyze_rec_bindings current env ~prefix:current.canonical bindings in
        analyze_expr current env' body
    | Texp_struct_item (item, body) ->
        let env', _ = analyze_structure_item current env ~prefix:current.canonical item in
        analyze_expr current env' body
    | Texp_function (params, body) ->
        let id = new_node t ~canonical:(Printf.sprintf "%s.<fn#%d>" current.canonical t.next_id)
          ~display:(if current.display = "" then "<closure>" else current.display)
          ~public:false ~arity:(function_arity params body) in
        id.return_val <- analyze_function_body id env params body;
        Node_ref { id = id.id; remaining = id.arity; captured = [] }
    | Texp_apply (fn, args) ->
        let fn_val = analyze_expr current env fn in
        let args =
          List.map (function
            | _, Arg x -> Some (analyze_expr current env x)
            | _, Omitted _ -> None) args
        in
        (* Arguments after an omitted label do not reach the function yet. *)
        let rec supplied = function
          | Some v :: rest -> v :: supplied rest
          | None :: _ | [] -> []
        in
        let result = apply_val current fn_val (supplied args) in
        if List.mem None args then Unknown_callable "partial labeled application" else result
    | Texp_send (obj, _) ->
        ignore (analyze_expr current env obj);
        add_unknown current "unresolved method dispatch" [];
        Unknown_callable "method dispatch"
    | Texp_new (_, lid, _) ->
        add_unknown current ("unresolved object instantiation " ^ String.concat "." (Longident.flatten lid.txt)) [];
        Unknown_callable "object"
    | Texp_instvar _ | Texp_setinstvar _ | Texp_override _ ->
        add_unknown current "unresolved object state" [];
        Non_fun
    | Texp_object _ ->
        add_unknown current "unresolved object expression" [];
        Non_fun
    | Texp_pack m ->
        add_unknown current "unresolved packed module" [];
        ignore (analyze_module_expr current env ~prefix:current.canonical m);
        Non_fun
    | Texp_letop { let_; ands; body; _ } ->
        List.iter (fun op -> ignore (analyze_expr current env op.bop_exp)) (let_ :: ands);
        let env' = bind current env body.c_lhs Non_fun in
        Option.iter (fun g -> ignore (analyze_expr current env' g)) body.c_guard;
        ignore (analyze_expr current env' body.c_rhs);
        add_unknown current ("unresolved binding operator " ^ let_.bop_op_name.txt) [];
        Non_fun
    | Texp_unreachable | Texp_extension_constructor _ -> Non_fun

  (* Apply [fn] to one or more arguments. Any beyond its arity go to the result. *)
  and apply_val current fn actual =
    let argc = List.length actual in
    if argc = 0 then fn else
    match fn with
    | Never -> Never
    | Prim_ref { display; prim; remaining; captured } ->
        let args = captured @ actual in
        if argc < remaining then
          Prim_ref { display; prim; remaining = remaining - argc; captured = args }
        else
          let now = List.take (List.length captured + remaining) args in
          let result = match prim, now with
            | "%apply", [f; x] | "%revapply", [x; f] -> apply_val current f [x]
            | "%lazy_force", [v] -> force_val current v
            | ("%raise" | "%reraise" | "%raise_notrace" | "%raise_with_backtrace"), _ -> Never
            | ("%identity" | "%opaque"), [v] -> v
            | _ ->
                record_prim_name current prim;
                (match Seed.classify_primitive prim with
                 | Cap cap -> add_cap current cap [display]
                 | Pure -> ()
                 | Unknown reason -> add_unknown current reason [display]);
                Non_fun
          in
          apply_val current result (List.drop remaining actual)
    | Sym_ref { canonical; display; arity; captured } ->
        (* The declared type may hide a body that runs after fewer arguments.
           [solve] checks the count against the definition when it has one. *)
        let args = captured @ actual in
        add_edge current (Sym_edge { canonical; display; arity; args = Some args });
        if List.length args < arity then Sym_ref { canonical; display; arity; captured = args }
        else if List.mem canonical ["Stdlib.failwith"; "Stdlib.invalid_arg"] then Never
        else Non_fun
    | Node_ref { id; remaining; captured } ->
        if argc < remaining then
          Node_ref { id; remaining = remaining - argc; captured = captured @ actual }
        else begin
          add_edge current (Node_edge (id, Some (captured @ List.take remaining actual)));
          apply_val current (Hashtbl.find t.nodes id).return_val (List.drop remaining actual)
        end
    | Param { id; name } ->
        current.direct_invoked <- (id, name, argc) :: current.direct_invoked;
        add_unknown current (callback_reason id name) [name];
        Unknown_callable ("callback " ^ name)
    | Unknown_callable desc ->
        add_unknown current ("unresolved call (" ^ desc ^ ")") [];
        Unknown_callable desc
    | Multi vs ->
        List.fold_left (fun acc v -> join_vals acc (apply_val current v actual)) Never vs
    | Non_fun | Suspended _ ->
        add_unknown current "unresolved call" [];
        Non_fun

  and force_val current = function
    | Never -> Never
    | Suspended id ->
        add_edge current (Node_edge (id, None));
        (Hashtbl.find t.nodes id).return_val
    | Multi vs ->
        List.fold_left (fun acc v -> join_vals acc (force_val current v)) Never vs
    | _ ->
        add_unknown current "unresolved lazy force" [];
        Non_fun

  and analyze_function_body node env params body =
    let param_infos =
      List.map (fun param ->
        let pid, pname, pat = match param.fp_kind with
          | Tparam_pat ({ pat_desc = Tpat_var (id, name, _); _ } as p) -> Some id, name.txt, p
          | Tparam_pat p -> Some param.fp_param, Ident.name param.fp_param, p
          | Tparam_optional_default (({ pat_desc = Tpat_var (id, name, _); _ } as p), default) ->
              ignore (analyze_expr node env default);
              Some id, name.txt, p
          | Tparam_optional_default (p, default) ->
              ignore (analyze_expr node env default);
              Some param.fp_param, Ident.name param.fp_param, p
        in
        pid, pname, pat) params
    in
    let extra = match body with Tfunction_cases _ -> [None, "match_arg"] | Tfunction_body _ -> [] in
    node.param_ids <- List.map (fun (pid, pname, _) -> pid, pname) param_infos @ extra;
    let env' =
      List.fold_left (fun env (pid, pname, pat) ->
        bind node env pat (Param { id = pid; name = pname })) env param_infos
    in
    match body with
    | Tfunction_body body_expr ->
        analyze_expr node env' body_expr
    | Tfunction_cases { cases; param; _ } ->
        let env' = Ident.Map.add param (Param { id = None; name = "match_arg" }) env' in
        List.fold_left (fun acc case ->
          let cenv = bind node env' case.c_lhs Non_fun in
          Option.iter (fun g -> ignore (analyze_expr node cenv g)) case.c_guard;
          join_vals acc (analyze_expr node cenv case.c_rhs)) Never cases

  and analyze_binding current env ~prefix (vb : value_binding) =
    match vb.vb_pat.pat_desc, vb.vb_expr.exp_desc with
    | Tpat_var (id, name, _), Texp_function (params, body) ->
        let canonical = prefix ^ "." ^ name.txt in
        let display = canonical in
        let arity = function_arity params body in
        let node = new_node t ~canonical ~display ~public:(prefix <> current.canonical || current.public) ~arity in
        register_ident id node;
        node.return_val <- analyze_function_body node env params body;
        Node_ref { id = node.id; remaining = arity; captured = [] }
    | Tpat_var (id, name, _), _ ->
        let v = analyze_expr current env vb.vb_expr in
        let canonical = prefix ^ "." ^ name.txt in
        let node = new_node t ~canonical ~display:canonical ~public:false ~arity:0 in
        node.alias <- Some v;
        register_ident id node;
        v
    | _ ->
        let v = analyze_expr current env vb.vb_expr in
        ignore v;
        Non_fun

  and analyze_rec_bindings current env ~prefix bindings =
    let pre =
      List.filter_map (fun (vb : value_binding) ->
        match vb.vb_pat.pat_desc, vb.vb_expr.exp_desc with
        | Tpat_var (id, name, _), Texp_function (params, body) ->
            let canonical = prefix ^ "." ^ name.txt in
            let node = new_node t ~canonical ~display:canonical ~public:true ~arity:(function_arity params body) in
            register_ident id node;
            Some (id, vb, node, params, body)
        | _ -> None) bindings
    in
    let env' =
      List.fold_left (fun env (id, _, node, _, _) ->
        Ident.Map.add id (Node_ref { id = node.id; remaining = node.arity; captured = [] }) env) env pre
    in
    let processed = List.map (fun (_, vb, _, _, _) -> vb) pre in
    let env' =
      List.fold_left (fun env vb ->
        if List.memq vb processed then env
        else
          let v = analyze_binding current env ~prefix vb in
          bind current env vb.vb_pat v) env' bindings
    in
    List.iter (fun (_, _, node, params, body) ->
      node.return_val <- analyze_function_body node env' params body) pre;
    env'

  and analyze_module_expr current env ~prefix m =
    match m.mod_desc with
    | Tmod_structure s ->
        let members = Hashtbl.create 16 in
        let _ = analyze_items current env ~prefix (Some members) s.str_items in
        members
    | Tmod_constraint (inner, _, _, _) ->
        analyze_module_expr current env ~prefix inner
    | Tmod_ident (path, _) ->
        (match Path.flatten (Env.normalize_module_path None m.mod_env path) with
         | `Ok (id, []) when not (Ident.persistent id) ->
             Option.value (Hashtbl.find_opt t.module_members id) ~default:(Hashtbl.create 1)
         | _ -> Hashtbl.create 1)
    | Tmod_functor _ -> Hashtbl.create 1
    | _ ->
        add_unknown current ("unresolved module expression " ^ prefix) [];
        Hashtbl.create 1

  and analyze_structure_item current env ~prefix item =
    match item.str_desc with
    | Tstr_eval (expr, _) ->
        ignore (analyze_expr current env expr);
        env, None
    | Tstr_value (Nonrecursive, bindings) ->
        let env' =
          List.fold_left (fun env vb ->
            let v = analyze_binding current env ~prefix vb in
            bind current env vb.vb_pat v) env bindings
        in
        let bound =
          List.filter_map (fun vb ->
            match vb.vb_pat.pat_desc with
            | Tpat_var (id, name, _) -> Some (name.txt, Ident.Map.find id env')
            | _ -> None) bindings
        in
        env', Some bound
    | Tstr_value (Recursive, bindings) ->
        let env' = analyze_rec_bindings current env ~prefix bindings in
        let bound =
          List.filter_map (fun vb ->
            match vb.vb_pat.pat_desc with
            | Tpat_var (id, name, _) ->
                Option.map (fun v -> name.txt, v) (Ident.Map.find_opt id env')
            | _ -> None) bindings
        in
        env', Some bound
    | Tstr_module mb ->
        let bound = match mb.mb_id, mb.mb_name.txt with
          | Some id, Some name ->
              let nested = prefix ^ "." ^ name in
              let members = analyze_module_expr current env ~prefix:nested mb.mb_expr in
              Hashtbl.replace t.module_members id members;
              ()
          | _ ->
              ignore (analyze_module_expr current env ~prefix:(prefix ^ ".<anon>") mb.mb_expr)
        in
        let _ = bound in
        env, None
    | Tstr_recmodule mbs ->
        List.iter (fun mb ->
          match mb.mb_id, mb.mb_name.txt with
          | Some id, Some name ->
              let nested = prefix ^ "." ^ name in
              let members = analyze_module_expr current env ~prefix:nested mb.mb_expr in
              Hashtbl.replace t.module_members id members
          | _ -> ()) mbs;
        env, None
    | Tstr_include inc ->
        let members = analyze_module_expr current env ~prefix:(prefix ^ ".<include>") inc.incl_mod in
        let env' =
          match inc.incl_mod.mod_desc with
          | Tmod_structure _ -> env
          | _ -> env
        in
        let items = Hashtbl.fold (fun k v acc -> (k, v) :: acc) members [] in
        env', (if items = [] then None else Some items)
    | Tstr_primitive _ | Tstr_type _ | Tstr_typext _ | Tstr_exception _
    | Tstr_modtype _ | Tstr_open _ | Tstr_class _ | Tstr_class_type _
    | Tstr_attribute _ -> env, None

  and analyze_items current env ~prefix members items =
    List.fold_left (fun env item ->
      let env', bound = analyze_structure_item current env ~prefix item in
      (match members, bound with
       | Some table, Some pairs -> List.iter (fun (name, v) -> Hashtbl.replace table name v) pairs
       | _ -> ());
      env') env items
  in
  let init_sym = modname ^ ".<init>" in
  let init_node = new_node t ~canonical:init_sym ~display:init_sym ~public:false ~arity:0 in
  Hashtbl.replace t.module_inits modname init_node.id;
  ignore (analyze_items init_node Ident.Map.empty ~prefix:modname None structure.str_items)

let add_implementation t ~modname structure (_signature : Types.signature) =
  analyze_structure t ~modname structure

let best_path a b =
  let la = List.length a and lb = List.length b in
  if la < lb then a
  else if lb < la then b
  else if compare a b <= 0 then a
  else b

let prepend step path =
  match path with
  | head :: _ when head = step -> path
  | _ -> step :: path

let merge_caps dst prefix src_caps =
  let changed = ref false in
  let next =
    CapMap.fold (fun cap path acc ->
      let path' = prepend prefix path in
      match CapMap.find_opt cap acc with
      | None -> changed := true; CapMap.add cap path' acc
      | Some prev ->
          let chosen = best_path prev path' in
          if chosen <> prev then (changed := true; CapMap.add cap chosen acc)
          else acc) src_caps dst
  in
  !changed, next

let merge_unknowns dst prefix src_unknowns =
  let changed = ref false in
  let next =
    List.fold_left (fun acc (u : unknown_edge) ->
      let path' = prepend prefix u.path in
      match StrMap.find_opt u.reason acc with
      | None -> changed := true; StrMap.add u.reason path' acc
      | Some prev ->
          let chosen = best_path prev path' in
          if chosen <> prev then (changed := true; StrMap.add u.reason chosen acc)
          else acc) dst src_unknowns
  in
  !changed, next

let solve ?(fingerprints = true) t =
  let count = t.next_id in
  let caps = Array.init count (fun id -> (Hashtbl.find t.nodes id).direct_caps) in
  let unknowns =
    Array.init count (fun id ->
      let n = Hashtbl.find t.nodes id in
      List.fold_left (fun m (u : unknown_edge) ->
        match StrMap.find_opt u.reason m with
        | None -> StrMap.add u.reason u.path m
        | Some prev -> StrMap.add u.reason (best_path prev u.path) m)
        StrMap.empty n.direct_unknowns)
  in
  let assumptions = Array.make count StrSet.empty in
  let prims = Array.init count (fun id -> (Hashtbl.find t.nodes id).direct_prims) in
  let unknown_list m =
    StrMap.bindings m |> List.map (fun (reason, path) -> { reason; path })
  in
  let resolve_edge caller edge =
    match edge with
    | Node_edge (id, args) ->
        let callee = Hashtbl.find t.nodes id in
        `Node (id, callee.display, args)
    | Sym_edge { canonical; display; args; _ } ->
        match Hashtbl.find_opt t.by_symbol canonical with
        | Some id ->
            let callee = Hashtbl.find t.nodes id in
            `Node (id, callee.display, args)
        | None ->
            match Hashtbl.find_opt t.imports canonical with
            | Some (imp_display, imp_summary) ->
                `Imported (display, imp_display, imp_summary)
            | None ->
                let _ = caller in
                `Ext (Seed.classify_external canonical display, display)
  in
  (* Expand symbolic external edges, imported library contracts, and eta-reduced function aliases before fixed-point propagation. *)
  let record_cap id cap path =
    caps.(id) <- CapMap.update cap (function
      | None -> Some path
      | Some prev -> Some (best_path prev path)) caps.(id)
  in
  let record_unknown id reason path =
    unknowns.(id) <-
      match StrMap.find_opt reason unknowns.(id) with
      | None -> StrMap.add reason path unknowns.(id)
      | Some prev -> StrMap.add reason (best_path prev path) unknowns.(id)
  in
  let apply_import id display imp_display (imp_summary : summary) =
    let step path =
      let p = if imp_display <> display && imp_display <> "" then prepend imp_display path else path in
      prepend display p
    in
    List.iter (fun (cap, path) -> record_cap id cap (step path)) imp_summary.capabilities;
    List.iter (fun (u : unknown_edge) -> record_unknown id u.reason (step u.path)) imp_summary.unknowns;
    List.iter (fun a -> assumptions.(id) <- StrSet.add a assumptions.(id)) imp_summary.assumptions
  in
  let rec expand_alias id = function
    | Prim_ref { display; prim; _ } ->
        if String.length prim > 0 && prim.[0] <> '%' then
          prims.(id) <- StrSet.add prim prims.(id);
        (match Seed.classify_primitive prim with
         | Cap cap -> record_cap id cap [display]
         | Pure -> ()
         | Unknown reason -> record_unknown id reason [display])
    | Sym_ref { canonical; display; _ } ->
        (match Hashtbl.find_opt t.by_symbol canonical with
         | Some _ -> ()
         | None ->
             match Hashtbl.find_opt t.imports canonical with
             | Some (imp_display, imp_summary) -> apply_import id display imp_display imp_summary
             | None ->
                 match Seed.classify_external canonical display with
                 | Cap cap -> record_cap id cap [display]
                 | Pure -> ()
                 | Unknown reason -> record_unknown id reason [display])
    | Param { id = pid; name } -> record_unknown id (callback_reason pid name) [name]
    | Unknown_callable desc -> record_unknown id ("unresolved alias (" ^ desc ^ ")") []
    | Multi xs -> List.iter (expand_alias id) xs
    | Node_ref _ | Non_fun | Never | Suspended _ -> ()
  in
  for id = 0 to count - 1 do
    let node = Hashtbl.find t.nodes id in
    Option.iter (expand_alias id) node.alias;
    List.iter (fun edge ->
      let resolved = resolve_edge node edge in
      (match edge, resolved with
       | Sym_edge { display; arity; args = Some args; _ }, (`Imported _ | `Ext _)
         when List.length args > arity ->
           record_unknown id "unresolved over-applied return" [display]
       | _ -> ());
      match resolved with
      | `Node _ -> ()
      | `Imported (display, imp_display, imp_summary) ->
          apply_import id display imp_display imp_summary
      | `Ext (Cap cap, display) ->
          record_cap id cap [display]
      | `Ext (Pure, _) -> ()
      | `Ext (Unknown reason, display) ->
          record_unknown id reason [display]) node.edges
  done;
  (* Also propagate non-function alias nodes to the underlying function/external summary. *)
  let alias_edges node =
    let rec of_val acc = function
      | Node_ref { id; captured; _ } ->
          Node_edge (id, if captured = [] then None else Some captured) :: acc
      | Sym_ref { canonical; display; arity; captured } ->
          Sym_edge { canonical; display; arity; args = if captured = [] then None else Some captured } :: acc
      | Multi xs -> List.fold_left of_val acc xs
      | Prim_ref _ | Param _ | Unknown_callable _ | Non_fun | Never | Suspended _ -> acc
    in
    match node.alias with None -> [] | Some v -> of_val [] v
  in
  (* Propagate formally invoked callback parameter Idents through wrappers and local helpers. *)
  let invoked =
    Array.init count (fun id ->
      (Hashtbl.find t.nodes id).direct_invoked)
  in
  (* The most arguments [id] passes to its parameter [pid], if it calls it. *)
  let invoked_args id pid =
    List.fold_left (fun most -> function
      | Some x, _, n when Ident.same x pid -> max most (Some n)
      | _ -> most) None invoked.(id)
  in
  let add_invoked id pid pname n =
    invoked_args id pid < Some n && begin
      invoked.(id) <- (Some pid, pname, n) :: invoked.(id);
      true
    end
  in
  let inv_dirty = ref true in
  while !inv_dirty do
    inv_dirty := false;
    for id = 0 to count - 1 do
      let node = Hashtbl.find t.nodes id in
      List.iter (fun edge ->
        match resolve_edge node edge with
        | `Ext _ | `Imported _ -> ()
        | `Node (callee_id, callee_display, args_opt) ->
            let callee = Hashtbl.find t.nodes callee_id in
            if callee_display = node.display then
              List.iter (function
                | Some pid, pname, n ->
                    if List.exists (function Some x, _ -> Ident.same x pid | _ -> false) node.param_ids
                       && add_invoked id pid pname n
                    then inv_dirty := true
                | None, _, _ -> ()) invoked.(callee_id);
            (match args_opt with
             | None -> ()
             | Some actuals ->
                 List.iteri (fun idx (cal_pid_opt, _) ->
                   match Option.bind cal_pid_opt (invoked_args callee_id) with
                   | Some n when idx < List.length actuals ->
                       let rec collect_param = function
                         | Param { id = Some pid; name } ->
                             if add_invoked id pid name n then inv_dirty := true;
                             record_unknown id (callback_reason (Some pid) name) [name]
                         | Multi xs -> List.iter collect_param xs
                         | _ -> ()
                       in
                       collect_param (List.nth actuals idx)
                   | _ -> ()) callee.param_ids)) (node.edges @ alias_edges node)
    done
  done;
  (* Expand supplied concrete callback arguments and mask satisfied formal callback unknowns per call edge. *)
  let extra_node_edges = Array.make count [] in
  let rec call_value id n = function
    | Never -> ()
    | Node_ref { id = fn_id; remaining; _ } ->
        extra_node_edges.(id) <- (fn_id, []) :: extra_node_edges.(id);
        if n > remaining then
          call_value id (n - remaining) (Hashtbl.find t.nodes fn_id).return_val
    | Sym_ref { canonical; display; arity; captured } ->
        let total = List.length captured + n in
        (match Hashtbl.find_opt t.by_symbol canonical with
         | Some fn_id ->
             extra_node_edges.(id) <- (fn_id, []) :: extra_node_edges.(id);
             call_result id fn_id total
         | None ->
             if total > arity then record_unknown id "unresolved over-applied return" [display];
             match Hashtbl.find_opt t.imports canonical with
             | Some (imp_display, imp_summary) -> apply_import id display imp_display imp_summary
             | None ->
                 match Seed.classify_external canonical display with
                 | Cap cap -> record_cap id cap [display]
                 | Pure -> ()
                 | Unknown reason -> record_unknown id reason [display])
    | Prim_ref { display; prim; remaining; _ } ->
        if n > remaining then record_unknown id "unresolved over-applied return" [display];
        if String.length prim > 0 && prim.[0] <> '%' then
          prims.(id) <- StrSet.add prim prims.(id);
        (match Seed.classify_primitive prim with
         | Cap cap -> record_cap id cap [display]
         | Pure -> ()
         | Unknown reason -> record_unknown id reason [display])
    | Param { id = pid; name } ->
        record_unknown id (callback_reason pid name) [name]
    | Multi xs -> List.iter (call_value id n) xs
    | Non_fun | Unknown_callable _ | Suspended _ ->
        record_unknown id "unresolved callback" []
  (* [total] arguments may run more than the callee's own body. *)
  and call_result id callee_id total =
    let callee = Hashtbl.find t.nodes callee_id in
    if callee.arity = 0 then
      call_value id total (Option.value callee.alias ~default:Non_fun)
    else if total > callee.arity then
      call_value id (total - callee.arity) callee.return_val
  in
  let resolved_edges =
    Array.init count (fun id ->
      let node = Hashtbl.find t.nodes id in
      List.iter (fun edge ->
        match edge, resolve_edge node edge with
        | Sym_edge { args = Some args; _ }, `Node (callee_id, _, _) ->
            call_result id callee_id (List.length args)
        | _ -> ()) node.edges;
      List.filter_map (fun edge ->
        match resolve_edge node edge with
        | `Ext _ | `Imported _ -> None
        | `Node (callee_id, _, args_opt) ->
            let callee = Hashtbl.find t.nodes callee_id in
            let masked = match args_opt with
              | None -> []
              | Some actuals ->
                  List.mapi (fun idx (cal_pid_opt, cal_pname) ->
                    match Option.bind cal_pid_opt (invoked_args callee_id) with
                    | Some n when idx < List.length actuals ->
                        call_value id n (List.nth actuals idx);
                        Some (callback_reason cal_pid_opt cal_pname)
                    | _ -> None) callee.param_ids
                  |> List.filter_map Fun.id
            in
            Some (callee_id, masked)) (node.edges @ alias_edges node))
  in
  for id = 0 to count - 1 do
    resolved_edges.(id) <- resolved_edges.(id) @ extra_node_edges.(id)
  done;
  let dirty = ref true in
  while !dirty do
    dirty := false;
    for id = 0 to count - 1 do
      let node = Hashtbl.find t.nodes id in
      List.iter (fun (callee_id, masked) ->
        let callee_display = (Hashtbl.find t.nodes callee_id).display in
        let merged_assump = StrSet.union assumptions.(id) assumptions.(callee_id) in
        if not (StrSet.equal merged_assump assumptions.(id)) then begin
          assumptions.(id) <- merged_assump;
          dirty := true
        end;
        let merged_prims = StrSet.union prims.(id) prims.(callee_id) in
        if not (StrSet.equal merged_prims prims.(id)) then begin
          prims.(id) <- merged_prims;
          dirty := true
        end;
        let filtered_unknowns =
          unknown_list unknowns.(callee_id)
          |> List.filter (fun (u : unknown_edge) -> not (List.mem u.reason masked))
        in
        let step =
          if callee_display = node.display || callee_display = ""
          then [] else [callee_display]
        in
        match step with
        | [] ->
            let ch1, next_caps =
              CapMap.fold (fun cap path (ch, acc) ->
                match CapMap.find_opt cap acc with
                | None -> true, CapMap.add cap path acc
                | Some prev ->
                    let chosen = best_path prev path in
                    (ch || chosen <> prev), CapMap.add cap chosen acc)
                caps.(callee_id) (false, caps.(id))
            in
            caps.(id) <- next_caps;
            let ch2, next_unk =
              List.fold_left (fun (ch, acc) (u : unknown_edge) ->
                match StrMap.find_opt u.reason acc with
                | None -> true, StrMap.add u.reason u.path acc
                | Some prev ->
                    let chosen = best_path prev u.path in
                    (ch || chosen <> prev), StrMap.add u.reason chosen acc)
                (false, unknowns.(id)) filtered_unknowns
            in
            unknowns.(id) <- next_unk;
            if ch1 || ch2 then dirty := true
        | [prefix] ->
            let ch1, next_caps = merge_caps caps.(id) prefix caps.(callee_id) in
            caps.(id) <- next_caps;
            let ch2, next_unk = merge_unknowns unknowns.(id) prefix filtered_unknowns in
            unknowns.(id) <- next_unk;
            if ch1 || ch2 then dirty := true
        | _ -> assert false) resolved_edges.(id)
    done
  done;
  let public_unknowns id =
    StrMap.fold (fun reason path merged ->
      StrMap.update (public_reason reason) (function
        | None -> Some path
        | Some prev -> Some (best_path prev path)) merged) unknowns.(id) StrMap.empty
    |> unknown_list
  in
  let build_summary id =
    let node = Hashtbl.find t.nodes id in
    let strip_self path =
      match path with
      | head :: rest when head = node.display && rest <> [] -> rest
      | _ -> path
    in
    let capabilities =
      CapMap.bindings caps.(id)
      |> List.map (fun (c, p) -> c, strip_self p)
    in
    let unk =
      public_unknowns id
      |> List.map (fun u -> { u with path = strip_self u.path })
    in
    { capabilities; unknowns = unk; assumptions = StrSet.elements assumptions.(id) }
  in
  let compute_fingerprint root_id =
    let assigned = Hashtbl.create 16 in
    let order = ref [] in
    let rec assign u =
      if Hashtbl.mem assigned u then ()
      else begin
        let idx = Hashtbl.length assigned in
        Hashtbl.add assigned u idx;
        order := u :: !order;
        let outs =
          List.sort (fun (a, ma) (b, mb) ->
            let na = Hashtbl.find t.nodes a and nb = Hashtbl.find t.nodes b in
            let ka = if String.contains na.canonical '<' then "<closure>" else na.canonical in
            let kb = if String.contains nb.canonical '<' then "<closure>" else nb.canonical in
            let c = String.compare ka kb in
            if c <> 0 then c else compare ma mb) resolved_edges.(u)
        in
        List.iter (fun (v, _) -> assign v) outs
      end
    in
    assign root_id;
    let buf = Buffer.create 256 in
    List.iter (fun u ->
      let n = Hashtbl.find t.nodes u in
      let idx = Hashtbl.find assigned u in
      let label = if String.contains n.canonical '<' then "<closure>" else n.canonical in
      Printf.bprintf buf "N%d:%s:arity=%d:params=[%s]\n"
        idx label n.arity (String.concat "," (List.map snd n.param_ids));
      CapMap.iter (fun c p ->
        Printf.bprintf buf "C:%s=%s\n" (Contracts.capability_name c) (String.concat "->" p)) caps.(u);
      List.iter (fun (uk : unknown_edge) ->
        Printf.bprintf buf "U:%s=%s\n" uk.reason (String.concat "->" uk.path)) (public_unknowns u);
      List.iter (fun p -> Printf.bprintf buf "P:%s\n" p) (StrSet.elements prims.(u));
      List.iter (fun a -> Printf.bprintf buf "A:%s\n" a) (StrSet.elements assumptions.(u));
      List.iter (fun edge ->
        match resolve_edge n edge with
        | `Node _ -> ()
        | `Imported (display, imp_display, imp_sum) ->
            Printf.bprintf buf "I:%s=%s:%s\n" display imp_display (Sha256.to_hex (Sha256.string (
              String.concat ";" (List.map (fun (c, p) -> Contracts.capability_name c ^ ":" ^ String.concat "/" p) imp_sum.capabilities)
              ^ "|" ^ String.concat ";" (List.map (fun u -> u.reason ^ ":" ^ String.concat "/" u.path) imp_sum.unknowns)
              ^ "|" ^ String.concat ";" imp_sum.assumptions)))
        | `Ext (outcome, display) ->
            let tag = match outcome with
              | Cap c -> "cap:" ^ Contracts.capability_name c
              | Pure -> "pure"
              | Unknown r -> "unk:" ^ r
            in
            Printf.bprintf buf "E:%s=%s\n" display tag) (n.edges @ alias_edges n);
      let outs =
        List.map (fun (v, masked) ->
          Hashtbl.find assigned v, String.concat "," (List.sort String.compare (List.map public_reason masked)))
          resolved_edges.(u)
        |> List.sort compare
      in
      List.iter (fun (vi, m) -> Printf.bprintf buf "G:%d[%s]\n" vi m) outs) (List.rev !order);
    Sha256.to_hex (Sha256.string (Buffer.contents buf))
  in
  let summaries = Hashtbl.create 64 in
  let prim_tbl = Hashtbl.create 64 in
  let fp_tbl = Hashtbl.create 64 in
  Hashtbl.iter (fun symbol id ->
    Hashtbl.replace summaries symbol (build_summary id);
    Hashtbl.replace prim_tbl symbol (StrSet.elements prims.(id));
    if fingerprints then Hashtbl.replace fp_tbl symbol (compute_fingerprint id)) t.by_symbol;
  let inits = Hashtbl.create 16 in
  Hashtbl.iter (fun modname id ->
    Hashtbl.replace inits modname (build_summary id)) t.module_inits;
  { summaries; inits; prims = prim_tbl; fingerprints = fp_tbl }

let find results symbol = Hashtbl.find_opt results.summaries symbol
let module_init results modname = Hashtbl.find_opt results.inits modname
let native_externals results symbol =
  match Hashtbl.find_opt results.prims symbol with Some ps -> ps | None -> []
let definition_fingerprint results symbol = Hashtbl.find_opt results.fingerprints symbol
let bindings results =
  Hashtbl.fold (fun k v acc -> (k, v) :: acc) results.summaries []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let format_path path = String.concat " -> " path

let format_summary s =
  let caps =
    "{" ^ String.concat ", " (List.map (fun (c, _) -> Contracts.capability_name c) s.capabilities) ^ "}"
  in
  if s.unknowns = [] then caps else caps ^ " (incomplete)"

let summary_json s =
  let open Tool_json in
  object_ [
    "capabilities", list (fun (cap, path) ->
      object_ [
        "capability", string (Contracts.capability_name cap);
        "via", list string path;
      ]) s.capabilities;
    "unknowns", list (fun (u : unknown_edge) ->
      object_ [
        "reason", string u.reason;
        "via", list string u.path;
      ]) s.unknowns;
    "assumptions", list string s.assumptions;
    "closed", string_of_bool (s.unknowns = []);
    "summary", string (format_summary s);
  ]
