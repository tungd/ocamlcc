(* Codegen function, trampoline group, and closure emission. *)

open Codegen_ctx
open Qbe_il

let emit_group_wrapper b ~wrapper_name ~pass_clos ~target_global ~arity
    ~tag_opt ~group_arity : unit =
  let clos_p = fresh_name b "clos" in
  let param_names = List.init arity (fun _ -> fresh_name b "carg") in
  let param_vals = List.map (fun n -> Temp n) param_names in
  let call_args =
    let clos_prefix = if pass_clos then [ (Long, Temp clos_p) ] else [] in
    match tag_opt with
    | Some tag ->
        let padded = pad_to group_arity param_vals in
        clos_prefix
        @ ((Long, Int tag) :: List.map (fun v -> (Long, v)) padded)
    | None -> clos_prefix @ List.map (fun v -> (Long, v)) param_vals
  in
  let call = { fn = Global target_global; args = call_args } in
  let insts, term =
    if fits_tailcall b ~incoming_arity:(arity + 1) (List.length call_args) then
      [], Tail_call call
    else
      let result = fresh_temp b "wres" in
      [Call (Long, result, call)], Ret (Some result)
  in
  let func =
    { name = wrapper_name;
      export = false;
      retty = Some Long;
      params = (Long, clos_p) :: List.map (fun n -> (Long, n)) param_names;
      blocks =
        [ { label = "start"; insts; term } ] }
  in
  add_function b func

let allocate_closure b ~code_sym ~arity ~captures =
  let byte_size = 16 + (8 * captures) in
  let obj =
    allocate_block b "clos" ~tag:arc_tag_closure ~scan:captures ~bytes:byte_size in
  emit b (Store (Storel, Global code_sym, obj));
  let arity_addr = ptr_offset b obj 8 "arityp" in
  emit b (Store (Storel, Int (Int64.of_int arity), arity_addr));
  obj

let closure_value_of b id : t =
  let data_sym =
    closure_wrapper b id (fun () ->
        let info = function_info b id in
        let wrapper_name = alloc_global_name b id in
        emit_group_wrapper b ~wrapper_name ~pass_clos:false
          ~target_global:info.global ~arity:info.arity ~tag_opt:info.tag
          ~group_arity:info.group_arity;
        let sym = next_data_name b "clos" in
        add_immortal_data b sym ~tag:arc_tag_closure ~scan:0 ~byte_size:16l ~reserved:0l
          [D_ref (wrapper_name, 0L); D_long (Int64.of_int info.arity)])
  in
  static_payload_ptr b "pclos" data_sym

let capture_address b closure i = ptr_offset b closure (16 + 8 * i) "envp"

let store_captures b closure captures resolve =
  List.iteri (fun i id ->
    let value = resolve id in
    emit b (Store (Storel, value, capture_address b closure i))) captures

let bind_closure b id owner captures param =
  let closure = mark_heap b (Temp param) in
  bind_value b id closure;
  Option.iter (fun owner -> bind_value b owner closure) owner;
  List.iteri (fun i capture ->
    let address = capture_address b (Temp param) i in
    bind_value b capture (emit_load b "env" Loadl Long address)) captures

let alloc_closure b code_sym arity (env : Ident.t list) : t =
  let n_env = List.length env in
  let obj = allocate_closure b ~code_sym ~arity ~captures:n_env in
  store_captures b obj env (fun id ->
    match find_ocaml_value b id, function_info_opt b id with
    | Some value, _ -> value
    | None, Some info when not info.has_closure -> closure_value_of b id
    | None, _ ->
        failwith (Printf.sprintf "codegen: unbound captured variable %s" (sanitize (Ident.name id))));
  mark_heap b obj

let emit_entry_dispatch b selector entries =
  let rec emit_chain = function
    | [] -> close_block b Hlt
    | [_, entry, args] -> jump_to_tail_entry b entry args
    | (tag, entry, args) :: rest ->
        let equal = emit_cmp b "dspsel" Eq Long selector (Int tag) in
        let next = fresh_label b "dspnext" in
        add_entry_predecessor b entry args;
        close_block b (Br (equal, tail_entry_label entry, next));
        start_block b next;
        emit_chain rest
  in
  emit_chain entries

(* The lifted closure dispatcher is a constant switch on a formal parameter.
   Keep its entry finalizer poll and exception cleanup on every arm. *)
let tagged_loop id (lf : Anf.lfunction) =
  let rec arms = function
    | Anf.Switch (Var selector, { consts = _ :: _ :: _ as cases;
                                  blocks = []; fail = None; result_rep = None }) ->
        Some (selector, cases)
    | Let (id, PollFinalizers, rest) ->
        wrap (fun body -> Anf.Let (id, PollFinalizers, body)) rest
    | CheckExn (kind, err, rest) ->
        wrap (fun body -> Anf.CheckExn (kind, err, body)) rest
    | _ -> None
  and wrap prefix rest =
    Option.map (fun (selector, cases) ->
      selector, List.map (fun (tag, body) -> tag, prefix body) cases)
      (arms rest)
  in
  if lf.loop_scalars <> [] || not (Ident.Set.mem id (Codegen_analysis.tail_callees lf.body))
  then None
  else
    Option.bind (arms lf.body) (fun (selector, cases) ->
      List.find_mapi (fun i (param, kind) ->
        if Ident.same param selector && kind = Lambda.Pintval then Some (i, cases) else None)
        lf.params)

let compile_function compile_aexpr b id (lf : Anf.lfunction) ~has_closure
    ~(env : Ident.t list) : string =
  let g = (function_info b id).global in
  record_function b id (g, has_closure, List.length lf.params);
  let param_binders =
    List.map
      (fun (pid, _) -> (pid, fresh_name b (sanitize (Ident.name pid))))
      lf.params
  in
  let shadowed_ids =
    (if has_closure then id :: Option.to_list lf.closure_owner else [])
    @ Anf.bound_parameters lf
    @ env
  in
  let clos_param = fresh_name b "clos" in
  let param_ty pid =
    match List.assoc_opt pid lf.scalar_params with
    | None -> Long
    | Some rep -> Codegen_scalar.scalar_type rep
  in
  let retty = Option.fold ~none:Long ~some:Codegen_scalar.scalar_type lf.return_scalar in
  let loop_binders =
    List.map (fun (pid, _) ->
      let ty =
        match List.assoc_opt pid lf.loop_scalars with
        | None -> param_ty pid
        | Some (rep, _) -> Codegen_scalar.scalar_type rep
      in
      ty, fresh_name b "loop") lf.params
    @ List.map (fun _ -> Long, fresh_name b "loop_box") lf.loop_scalars
  in
  let dispatch = Option.map (fun (index, cases) ->
    index, List.map (fun (tag, body) ->
      let label = fresh_label b (Printf.sprintf "tag_%s_entry" (sanitize (string_of_int tag))) in
      tag_int tag, tail_entry label, body) cases) (tagged_loop id lf)
  in
  let tagged_entries = Option.map (fun (index, cases) ->
    index, List.map (fun (tag, entry, _) -> tag, entry) cases) dispatch in
  let ps = List.map (fun (pid, n) -> (param_ty pid, n)) param_binders in
  let params = if has_closure then (Long, clos_param) :: ps else ps in
  with_fn_state ?tagged_entries ~return_ty:retty b ~self:(Some id) ~entry_label:"loop"
    ~in_init:false ~incoming_arity:(List.length params) (fun () ->
      with_shadowed_vars b shadowed_ids (fun () ->
          if has_closure then bind_closure b id lf.closure_owner env clos_param;
          let start_values =
            List.map (fun (id, formal) ->
              let boxed = Temp formal in
              match List.assoc_opt id lf.loop_scalars with
              | None -> boxed
              | Some (Anf.Double_scalar, _) -> Codegen_scalar.load_double b boxed
              | Some (Integer_scalar kind, _) -> Codegen_scalar.unbox_bint b kind boxed)
              param_binders
            @ List.map (fun (id, _) -> Temp (List.assoc id param_binders)) lf.loop_scalars
          in
          let new_tick () =
            if lf.periodic_poll then Some (fresh_name b "poll_tick") else None
          in
          let tick = new_tick () in
          let with_tick binders = function
            | None -> binders
            | Some name -> binders @ [Word, name]
          in
          let bind_params binders =
            List.iter2 (fun pid (_, name) -> bind_value b pid (Temp name))
              (Anf.bound_parameters lf) binders
          in
          let emit_body binders tick body =
            bind_params binders;
            set_poll_tick b (Option.map (fun name -> Temp name) tick);
            let result = compile_aexpr b true body in
            close_ret b (Some result)
          in
          close_block b (Jmp "loop");
          start_block b "loop";
          emit_loc b id;
          (match dispatch with
          | None -> emit_body loop_binders tick lf.body
          | Some (index, cases) ->
              let args = List.map (fun (_, name) -> Temp name) (with_tick loop_binders tick) in
              let selector = List.nth args index in
              emit_entry_dispatch b selector
                (List.map (fun (tag, entry, _) -> tag, entry, args) cases);
              let case_binders = List.map (fun (_, entry, body) ->
                let params = List.map (fun (ty, _) -> ty, fresh_name b "arm_arg") loop_binders in
                let tick = new_tick () in
                start_block b (tail_entry_label entry);
                emit_body params tick body;
                entry, with_tick params tick) cases in
              List.iter (fun (entry, binders) ->
                insert_entry_phis b entry binders) case_binders);
          let init = match tick with None -> start_values | Some _ -> start_values @ [Int 0L] in
          insert_header_phis b (with_tick loop_binders tick) init;
          let func =
            { name = g;
              export = not has_closure && not lf.private_entry;
              retty = Some retty;
              params;
              blocks = finish_blocks b }
          in
          add_function b func));
  g

type group_member = {
  id : Ident.t;
  def : Anf.lfunction;
  captures : Ident.t list;
  tag : int64;
  entry : tail_entry;
  closure_phi : string option;
  argument_phis : string list;
}

let compile_scc_group compile_aexpr b gname ~export ~with_closure members =
  let members = List.mapi (fun i (id, (def : Anf.lfunction), captures) ->
    let entry = tail_entry (fresh_label b (sanitize (Ident.name id) ^ "_entry")) in
    let closure_phi = if with_closure then Some (fresh_name b "grp_env") else None in
    let argument_phis = List.map (fun _ -> fresh_name b "grp_arg") def.params in
    { id; def; captures; tag = Int64.of_int (i + 1); entry; closure_phi; argument_phis })
    members in
  let group_entries = List.fold_left (fun entries member ->
    Ident.Map.add member.id member.entry entries) Ident.Map.empty members in
  let max_arity = List.fold_left (fun arity member ->
    max arity (List.length member.argument_phis)) 0 members in
  let formal_clos = if with_closure then [fresh_name b "grpclos"] else [] in
  let formal_sel = fresh_name b "grpfn" in
  let formal_slots = List.init max_arity (fun _ -> fresh_name b "grpslot") in
  let long_binders = List.map (fun name -> Long, name) in
  let params = long_binders (formal_clos @ (formal_sel :: formal_slots)) in
  with_fn_state ~group_entries b ~self:None ~entry_label:"start"
    ~in_init:false ~incoming_arity:(List.length params) (fun () ->
      let entry_args member =
        let slots, _ = split_at (List.length member.argument_phis) formal_slots in
        List.map (fun name -> Temp name) (formal_clos @ slots)
      in
      (* The selector runs on external entry. Saturated tail calls into this
         group add arguments directly to the destination member's phis. *)
      emit_entry_dispatch b (Temp formal_sel)
        (List.map (fun member -> member.tag, member.entry, entry_args member) members);
      let ret_preds = ref [] in
      List.iter
        (fun { id; def; captures; entry; closure_phi; argument_phis; _ } ->
          start_block b (tail_entry_label entry);
          emit_loc b id;
          let shadowed =
            (if with_closure then id :: (Option.to_list def.closure_owner @ captures) else []) @ List.map fst def.params
          in
          with_shadowed_vars b shadowed (fun () ->
              Option.iter (bind_closure b id def.closure_owner captures) closure_phi;
              List.iter2
                (fun (pid, _) phi -> bind_value b pid (Temp phi))
                def.params argument_phis;
              let result = compile_aexpr b true def.body in
              if block_is_open b then begin
                ret_preds := (open_label b, result) :: !ret_preds;
                close_block b (Jmp "ret")
              end))
        members;
      (match !ret_preds with
      | [] ->
          start_block b "ret";
          close_block b Hlt
      | _ ->
          start_block b "ret";
          let res = emit_phi b "grpres" Long (List.rev !ret_preds) in
          close_block b (Ret (Some res)));
      List.iter (fun member ->
        let names = Option.to_list member.closure_phi @ member.argument_phis in
        insert_entry_phis b member.entry (long_binders names)) members;
      let func =
        { name = gname;
          export;
          retty = Some Long;
          params;
          blocks = finish_blocks b }
      in
      add_function b func)

let compile_group compile_aexpr b gname (members : (Ident.t * Anf.lfunction) list)
    : unit =
  let members_with_env = List.map (fun (id, lf) -> (id, lf, [])) members in
  let export = List.exists (fun (_, lf) -> not lf.Anf.private_entry) members in
  compile_scc_group compile_aexpr b gname ~export ~with_closure:false
    members_with_env

let define_pure_function compile_aexpr b id (lf : Anf.lfunction)
    (info : fn_info) : unit =
  match info.group_name with
  | Some gname ->
      with_uncompiled_group b gname (compile_group compile_aexpr b gname)
  | None ->
      (* An owning function and its borrowed worker can share a nested
         static binding. Its original identity selects a single symbol. *)
      if Option.is_none (emitted_function b id) then
        ignore (compile_function compile_aexpr b id lf ~has_closure:false ~env:[])

let compile_local_function ?self_id compile_aexpr b tail id (fn : Anf.lfunction) body =
  let env = Codegen_analysis.free_vars_of b ?self_id fn in
  let has_closure = Option.is_some fn.closure_owner || env <> [] in
  let arity = List.length fn.params in
  let code_sym = declare_local b id ~arity ~has_closure in
  ignore (compile_function compile_aexpr b id fn ~has_closure ~env);
  if has_closure then bind_value b id (alloc_closure b code_sym arity env);
  let result = compile_aexpr b tail body in
  if has_closure then forget_value b id;
  forget_function b id;
  result

let compile_fun_binding compile_aexpr b tail id (lf : Anf.lfunction) body =
  match function_info_opt b id with
  | Some info when not info.has_closure ->
      define_pure_function compile_aexpr b id lf info;
      compile_aexpr b tail body
  | _ -> compile_local_function compile_aexpr b tail id lf body

let compile_letrec compile_aexpr b tail (bindings : Anf.rec_binding list) body =
  match bindings with
  | [] -> compile_aexpr b tail body
  | rb :: _
    when
      match function_info_opt b rb.id with
      | Some info -> not info.has_closure
      | None -> false ->
      List.iter
        (fun (rb : Anf.rec_binding) ->
          let info = function_info b rb.id in
          define_pure_function compile_aexpr b rb.id rb.def info)
        bindings;
      compile_aexpr b tail body
  | [rb] -> compile_local_function ~self_id:rb.id compile_aexpr b tail rb.id rb.def body
  | _ ->
      let infos =
        List.map
          (fun (rb : Anf.rec_binding) ->
            let arity = List.length rb.def.params in
            let g = declare_local b rb.id ~arity ~has_closure:true in
            let env = Codegen_analysis.free_vars_of b ~self_id:rb.id rb.def in
            let obj = allocate_closure b ~code_sym:g ~arity ~captures:(List.length env) in
            bind_value b rb.id (mark_heap b obj);
            (rb, g, env, obj))
          bindings
      in
      let binding_ids = List.map (fun (rb : Anf.rec_binding) -> rb.id) bindings in
      let by_id = List.fold_left (fun map (((rb : Anf.rec_binding), _, _, _) as info) ->
        Ident.Map.add rb.id info map) Ident.Map.empty infos in
      let find_info id = Ident.Map.find id by_id in
      let capture_edges id =
        let _, _, captures, _ = find_info id in
        List.filter (fun capture -> Ident.Map.mem capture by_id) captures |> Ident.Set.of_list
      in
      let cyclic = List.fold_left (fun cyclic -> function
        | [id] when not (Ident.Set.mem id (capture_edges id)) -> cyclic
        | group -> List.fold_left (fun set id -> Ident.Set.add id set) cyclic group)
        Ident.Set.empty (Codegen_analysis.strongly_connected_components binding_ids capture_edges)
      in
      let cyclic_ids = List.filter (fun id -> Ident.Set.mem id cyclic) binding_ids in
      if cyclic_ids <> [] then
        Printf.eprintf
          "ocamlcc: warning: cyclic non-pure mutual let rec closures (%s) form an \
           ARC reference cycle; lift to top-level or call arc_collect ()\n%!"
          (String.concat ", " (List.map Ident.name cyclic_ids));
      List.iter (fun (_, _, captures, closure) ->
        store_captures b closure captures (fun id ->
          let value = Option.get (find_ocaml_value b id) in
          if Ident.Map.mem id by_id then
            emit b (Call_void { fn = Global "arc_retain_val"; args = [Long, value] });
          value)) infos;
      let arities =
        List.map (fun (rb : Anf.rec_binding) -> rb.id, List.length rb.def.params) bindings
      in
      let callee_edges id =
        let rb, _, _, _ = find_info id in
        Codegen_analysis.tail_callees ~arities rb.def.body
        |> Ident.Set.filter (fun callee ->
               not (Ident.same callee id)
               && Ident.Map.mem callee by_id)
      in
      let sccs =
        Codegen_analysis.strongly_connected_components binding_ids callee_edges
      in
      let group_comp_info =
        List.filter_map
          (fun comp ->
            if List.length comp < 2 then None
            else
              let gname = fresh_group_name b in
              let comp_infos = List.map find_info comp in
              assign_group b gname comp (fun previous entry ->
                emit_group_wrapper b ~wrapper_name:previous.global ~pass_clos:true
                  ~target_global:entry.global ~arity:entry.arity ~tag_opt:entry.tag
                  ~group_arity:entry.group_arity);
              Some (gname, comp_infos))
          sccs
      in
      List.iter
        (fun comp ->
          match comp with
          | [ id ] ->
              let rb, _, env, _ = find_info id in
              ignore
                (compile_function compile_aexpr b rb.id rb.def ~has_closure:true
                   ~env)
          | _ -> ())
        sccs;
      List.iter
        (fun (gname, comp_infos) ->
          let members =
            List.map
              (fun ((rb : Anf.rec_binding), _, env, _) -> (rb.id, rb.def, env))
              comp_infos
          in
          compile_scc_group compile_aexpr b gname ~export:false
            ~with_closure:true members)
        group_comp_info;
      let res = compile_aexpr b tail body in
      List.iter
        (fun ((rb : Anf.rec_binding), _, _, _) ->
          forget_value b rb.id;
          forget_function b rb.id)
        infos;
      res

let hooks : Codegen_expr.fn_hooks =
  { closure_value = closure_value_of;
    compile_fun_binding;
    compile_letrec }
