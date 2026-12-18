(* Codegen static analyses: pure definitions, mutual tail-call SCCs,
   free-variable filtering, and external module dependency collection. *)

let collect_pure_defs (e : Anf.aexpr) : (Ident.t * Anf.lfunction) list =
  let seen = Hashtbl.create 16 in
  List.filter (fun (id, _) ->
    if Hashtbl.mem seen id then false
    else begin Hashtbl.add seen id (); true end) (Anf.pure_defs e)

let free_vars_of (b : Codegen_ctx.t) ?self_id (lf : Anf.lfunction) :
    Ident.t list =
  Anf.function_free_vars lf
  |> Ident.Set.filter (fun v ->
         not (Option.exists (Ident.same v) self_id)
         && match Codegen_ctx.function_info_opt b v with
         | Some info -> info.has_closure
         | None -> true)
  |> Ident.Set.elements

let tail_callees ?(arities : (Ident.t * int) list option) (e : Anf.aexpr) :
    Ident.Set.t =
  let rec go (e : Anf.aexpr) =
    match e with
    | Anf.Let (id, App (Var callee, args), Halt (Var v))
      when Ident.same id v -> (
        match arities with
        | None -> Ident.Set.singleton callee
        | Some tbl -> (
            match
              List.find_opt (fun (k, _) -> Ident.same k callee) tbl
            with
            | Some (_, arity) when List.length args = arity ->
                Ident.Set.singleton callee
            | _ -> Ident.Set.empty))
    | LetJoin (_, _, body) | CheckExn (_, _, body) -> go body
    | ScalarIf _ | While _ | For _ -> Ident.Set.empty
    | expr -> Anf.fold_children (fun acc arm -> Ident.Set.union acc (go arm)) Ident.Set.empty expr
  in
  go e

let strongly_connected_components nodes edges =
  Digraph.strongly_connected_components nodes
    ~iter_successors:(fun node visit -> Ident.Set.iter visit (edges node))

let collect_globals self_sym (e : Anf.aexpr) : string list =
  let seen = Hashtbl.create 8 in
  let deps = ref [] in
  let add name =
    let s = Codegen_ctx.sanitize name in
    if s <> self_sym && not (Hashtbl.mem seen s) then begin
      Hashtbl.add seen s ();
      deps := s :: !deps
    end
  in
  let scan_cexpr (ce : Anf.cexpr) =
    match ce with
    | GetGlobal name | ImportDependency name -> add name
    | DirectApp (target, _) | DirectScalarApp (target, _, _, _) -> add target.unit_name
    | Ccall (("ocamlcc_effect_perform" | "ocamlcc_effect_runstack"
             | "ocamlcc_effect_resume" | "ocamlcc_effect_reperform"), _) ->
        (* Primitive calls can mention no module global. Initialize the
           public Effect exception constructors before any such call. *)
        add "Stdlib__Effect"
    | Ccall (("caml_lex_engine" | "caml_new_lex_engine"), _) ->
        (* An external declaration can reference only Lexing's types. *)
        add "Stdlib__Lexing"
    | _ -> ()
  in
  let rec scan_aexpr (e : Anf.aexpr) =
    (match e with
     | Let (_, Fun lf, _) | MutLet (_, Fun lf, _) -> scan_aexpr lf.body
     | Let (_, ce, _) | MutLet (_, ce, _) -> scan_cexpr ce
     | LetRec (bindings, _) ->
         List.iter (fun (rb : Anf.rec_binding) -> scan_aexpr rb.def.body) bindings
     | _ -> ());
    Anf.iter_children scan_aexpr e
  in
  scan_aexpr e;
  List.rev !deps
