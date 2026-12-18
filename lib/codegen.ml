(* ANF -> QBE IL program compiler. *)

open Codegen_ctx
open Qbe_il

let entry_point modules =
  let call_init name =
    Call_void { fn = Global ("ocamlcc_init_" ^ sanitize name); args = [] }
  in
  { name = "ocamlcc_module_init"; export = true; retty = None; params = [];
    blocks = [{ label = "start"; insts = List.map call_init modules; term = Ret None }] }

let load_pointer b addr =
  emit_load b "capture" Loadl Long addr

(* Cache a borrowed closure pointer during initialization. The published
   module remains its owner. The entry invokes the known body with the
   cached environment and the ordinary owned arguments. *)
let export_captured b mod_value path target arity =
  let name =
    "ocamlcc_direct_" ^ (module_prefix b) ^ "."
    ^ String.concat "." (List.map string_of_int path)
  in
  let slot = name ^ "_env" in
  add_data b { name = slot; export = false; align = Some 8;
               items = [D_long 0L] };
  let clos =
    List.fold_left (fun owner index ->
      load_pointer b (ptr_offset b owner (8 * index) "slot")) mod_value path
  in
  emit b (Store (Storel, clos, Global slot));
  with_fn_state b ~self:None ~entry_label:"start" ~in_init:false ~incoming_arity:arity
    (fun () ->
      start_block b "start";
      let clos = load_pointer b (Global slot) in
      emit_arc_if_heap b `Retain clos;
      let params = List.init arity (fun _ -> Long, fresh_name b "arg") in
      let args = (Long, clos) :: List.map (fun (ty, name) -> ty, Temp name) params in
      let res = return_call b ~tail:true { fn = Global target; args } in
      close_ret b (Some res);
      add_function b { name; export = true; retty = Some Long; params;
                   blocks = finish_blocks b });
  name

let compile_with_exports ?(target = Target.detect_host_target ()) ?(emit_entry = true)
    ?(optimize = true) ?(debug_info = false)
    ?(unicode_validation = fun _ -> None) ~exported ~effects ~inline_leaf ~borrowed
    (program : Anf.program) =
  let { Anf.module_ident; code; locs; inline_initializers; inline_bodies; scalar_workers; _ } = program in
  let unit_name = Ident.name module_ident in
  let mod_sym = sanitize unit_name in
  let may_suspend id = let yields, _, _ = effects id in yields in
  let locs = if debug_info then locs else Ident.Map.empty in
  let b = create ~target ~may_suspend ~optimize ~locs mod_sym in
  let defs = Codegen_analysis.collect_pure_defs code in
  List.iter (fun (id, (lf : Anf.lfunction)) ->
    ignore (declare_local b id ~arity:(List.length lf.params) ~has_closure:false)) defs;
  let def_idents = List.map fst defs in
  let callee_edges (id : Ident.t) : Ident.Set.t =
    match List.assoc_opt id defs with
    | None -> Ident.Set.empty
    | Some lf -> Codegen_analysis.tail_callees lf.body
    |> Ident.Set.filter (fun callee ->
           not (Ident.same callee id)
           && List.exists (fun (id', _) -> Ident.same id' callee) defs)
  in
  let sccs =
    Codegen_analysis.strongly_connected_components def_idents callee_edges
  in
  List.iter
    (fun comp ->
      if List.length comp >= 2 then begin
        let gname = fresh_group_name b in
        let members =
          List.map
            (fun id ->
              match List.assoc_opt id defs with
              | Some lf -> (id, lf)
              | None -> assert false)
            comp
        in
        declare_group b gname members;
        assign_group b gname comp (fun _ _ -> ())
      end)
    sccs;
  let global_sym = "ocamlcc_global_" ^ mod_sym in
  let init_sym = "ocamlcc_init_" ^ mod_sym in
  let deps = Codegen_analysis.collect_globals mod_sym code in
  add_data b { name = global_sym;
      export = true;
      align = Some 8;
      items = [ D_long 0L ] };
  start_block b "start";
  let should_init =
    define_temp b "doinit" (fun dst -> Call (Long, dst, { fn = Global "ocamlcc_init_try_enter";
           args = [ (Long, Global global_sym) ] })) in
  let ldone = fresh_label b "already_init" in
  let linit = fresh_label b "do_init" in
  close_block b (Br (should_init, linit, ldone));
  start_block b ldone;
  close_ret b None;
  start_block b linit;
  List.iter
    (fun dep ->
      let init = Option.value ~default:("ocamlcc_init_" ^ dep)
        (List.assoc_opt dep inline_initializers) in
      emit b (Call_void { fn = Global init; args = [] });
      let ex = emit_call b "depex" Long { fn = Global "ocamlcc_get_exn"; args = [] } in
      let has_ex = emit_cmp b "dephasex" Ne Long ex (Int 0L) in
      let ldep_err = fresh_label b "dep_err" in
      let ldep_ok = fresh_label b "dep_ok" in
      close_block b (Br (has_ex, ldep_err, ldep_ok));
      start_block b ldep_err;
      emit b
        (Call_void
           { fn = Global "ocamlcc_init_finish";
             args = [ (Long, Global global_sym); (Long, Int 0L) ] });
      close_ret b None;
      start_block b ldep_ok)
    deps;
  let mod_val = Codegen_expr.compile_aexpr Codegen_fn.hooks b false code in
  let exports = List.filter_map (fun (path, id) ->
    match emitted_function b id with
    | None -> None
    | Some (_, true, _) when not (block_is_open b) -> None
    | Some (target, has_closure, arity) ->
        let symbol =
          if has_closure then export_captured b mod_val path target arity else target
        in
        let yields, returns_immediate, raises = effects id in
        let inline_leaf = inline_leaf id in
        let inline_lambda = Ident.Map.find_opt id inline_bodies in
        let borrowed_entry = Option.bind (borrowed id) (fun (worker, flags) ->
          match emitted_function b worker with
          | Some (symbol, false, worker_arity) when arity = worker_arity -> Some (symbol, flags)
          | _ -> None) in
        let scalar_entry = Option.bind (Ident.Map.find_opt id scalar_workers) (fun (worker, sig_) ->
          match emitted_function b worker with
          | Some (symbol, false, worker_arity) when arity = worker_arity -> Some (symbol, sig_)
          | _ -> None) in
        Some (path, { Anf.unit_name; symbol; arity; yields; raises; returns_immediate; inline_init = None;
                      borrowed_entry; scalar_entry; inline_leaf; inline_lambda;
                      unicode_validation = unicode_validation id }))
    exported
  in
  if block_is_open b then begin
    emit b
      (Call_void
         { fn = Global "ocamlcc_init_finish";
           args = [ (Long, Global global_sym); (Long, mod_val) ] });
    close_ret b None
  end;
  let init_body =
    { name = "ocamlcc_init_body_" ^ mod_sym;
      export = false;
      retty = None;
      params = [];
      blocks = finish_blocks b }
  in
  (* A host can call an exported unit initializer directly. All OCaml
     application inside the initializer has an active mutator boundary. *)
  let init_func =
    { name = init_sym; export = true; retty = None; params = [];
      blocks = [{ label = "start";
        insts = [
          Call (Word, Temp "entered", { fn = Global "arc_mutator_enter"; args = [] });
          Call_void { fn = Global init_body.name; args = [] };
          Call_void { fn = Global "arc_mutator_leave"; args = [ (Word, Temp "entered") ] } ];
        term = Ret None }] }
  in
  let initializers =
    if emit_entry then [init_body; init_func; entry_point [mod_sym]]
    else [init_body; init_func]
  in
  finish_module b ~initializers, exports

let compile_program ?emit_entry program =
  fst (compile_with_exports ?emit_entry ~exported:[] ~effects:(fun _ -> true, false, Anf.May_raise)
         ~inline_leaf:(fun _ -> None) ~borrowed:(fun _ -> None) program)
