(* Codegen expression, control-flow, and primitive lowering. *)

open Codegen_ctx
open Qbe_il
open Codegen_scalar

type fn_hooks = {
  closure_value : Codegen_ctx.t -> Ident.t -> Qbe_il.t;
  compile_fun_binding :
    (Codegen_ctx.t -> bool -> Anf.aexpr -> Qbe_il.t) ->
    Codegen_ctx.t ->
    bool ->
    Ident.t ->
    Anf.lfunction ->
    Anf.aexpr ->
    Qbe_il.t;
  compile_letrec :
    (Codegen_ctx.t -> bool -> Anf.aexpr -> Qbe_il.t) ->
    Codegen_ctx.t ->
    bool ->
    Anf.rec_binding list ->
    Anf.aexpr ->
    Qbe_il.t;
}

let load_field b obj index =
  let addr = ptr_offset b obj (8 * index) "fldp" in
  emit_load b "fld" Loadl Long addr

let with_shadow_stack b emit_calls =
  let created = fresh_temp b "stackful" in
  let active = fresh_label b "shadow_active" in
  let done_ = fresh_label b "shadow_done" in
  (* An aligned word load is a relaxed atomic read on the supported
     targets. Root stacks ignore shadow calls even if a fiber is
     created between the push and the pop. *)
  emit b (Load (Loadw, Word, created, Global "ocamlcc_stackful_fibers_created"));
  close_block b (Br (created, active, done_));
  start_block b active;
  emit_calls ();
  close_block b (Jmp done_);
  start_block b done_

let call_void b fn args = emit b (Call_void { fn = Global fn; args })
let call_value b fn value = call_void b fn [Long, value]

let shadow_count n = Int (Int64.of_int n)

let shadow_push b values tokens =
  match values, tokens with
  | [], [] -> ()
  | [value], [] -> call_value b "arc_fiber_push" value
  | ([_; _] | [_; _; _] | [_; _; _; _]), [] ->
      let symbol = "arc_fiber_push" ^ string_of_int (List.length values) in
      call_void b symbol (List.map (fun value -> Long, value) values)
  | [], [token] -> call_value b "arc_fiber_push_reuse" token
  | _ ->
      let value_count = List.length values and token_count = List.length tokens in
      let batch = shadow_batch_slot b (value_count + token_count) in
      List.iteri (fun i root ->
        let dst = ptr_offset b batch (8 * i) "shadow_arg" in
        emit b (Store (Storel, root, dst))) (values @ tokens);
      call_void b "arc_fiber_push_batch"
        [Long, batch; Long, shadow_count value_count; Long, shadow_count token_count]

let shadow_pop b values tokens =
  match values, tokens with
  | 0, 0 -> ()
  | n, 0 -> call_value b "arc_fiber_pop" (shadow_count n)
  | 0, n -> call_value b "arc_fiber_pop_reuse" (shadow_count n)
  | _ -> call_void b "arc_fiber_pop_batch" [Long, shadow_count values; Long, shadow_count tokens]

let emit_finalizer_poll b idle =
  let check = fresh_label b "finalizers_check" in
  let run = fresh_label b "finalizers_run" in
  Option.iter (fun tick ->
    let phase = fresh_temp b "poll_phase" in
    let sample = fresh_label b "finalizers_sample" in
    emit b (Binop (And, Word, phase, tick, Int 63L));
    close_block b (Br (phase, idle, sample));
    start_block b sample) (poll_tick b);
  (* An aligned load is a relaxed atomic read on the supported targets. *)
  let work = emit_load b "poll_work" Loadl Long (Global "ocamlcc_poll_pending") in
  let active = emit_cmp b "finalizers_active" Ne Long work (Int 0L) in
  close_block b (Br (active, check, idle));
  start_block b check;
  let polled = emit_call b "polled" Long { fn = Global "ocamlcc_finalizers_due"; args = [] } in
  let due = emit_cmp b "finalizers_due" Ne Long polled unit_const in
  close_block b (Br (due, run, idle));
  start_block b run;
  call_void b "ocamlcc_poll_finalizers" []

let module_slot b id =
  "ocamlcc_modvar_" ^ (module_prefix b) ^ "_" ^ sanitize (Ident.unique_name id)

let rec compile_atom hooks b (a : Anf.atom) : t =
  match a with
  | ModuleSlot (id, _) ->
      emit_load b "modvar" Loadl Long (Global (module_slot b id))
  | BorrowedField (index, owner) -> load_field b (compile_atom hooks b owner) index
  | Var id -> (
      match find_ocaml_value b id with
      | Some v -> v
      | None -> (
          match function_info_opt b id with
          | Some info when not info.has_closure -> hooks.closure_value b id
          | _ ->
              failwith
                (Printf.sprintf "codegen: unbound variable %s"
                   (sanitize (Ident.name id)))))
  | MutVar id -> (
      match mutable_slot_opt b id with
      | Some slot ->
          let dst = emit_load b "mut" Loadl Long slot in
          if known_heap_slot b id then mark_heap b dst else dst
      | None -> (
          match bound_value_opt b id with
          | Some v -> v
          | None ->
              failwith
                (Printf.sprintf "codegen: unbound mutable variable %s"
                   (sanitize (Ident.name id)))))
  | Int n -> Int (tag_int n)
  | Char c -> Int (tag_int (Char.code c))
  | Unit -> unit_const
  | (String _ | Float _ | Int32 _ | Int64 _ | Nativeint _ | ConstFloatArray _ | ConstBlock _) as atom ->
      emit_constant b (Option.get (Anf.constant_of_atom atom))

let compile_untagged hooks b = function
  | Anf.Var id as atom ->
      (match untagged_index b id with
       | Some index -> index
       | None -> untag b (compile_atom hooks b atom))
  | atom -> untag b (compile_atom hooks b atom)

let compile_binop hooks b (op : Anf.binop) (a : Anf.atom) (c : Anf.atom) : t =
  let av = compile_atom hooks b a in
  let cv = compile_atom hooks b c in
  let arith opcode lhs rhs =
    emit_binop b "arith" opcode Long lhs rhs
  in
  let shift hint opcode lhs =
    let rhs = untag b cv in
    retag b (emit_binop b hint opcode Long lhs rhs)
  in
  match op with
  | Add -> (
      match av, cv with
      | Int k, x | x, Int k -> arith Add x (Int (Int64.sub k 1L))
      | _ -> arith Sub (arith Add av cv) (Int 1L))
  | Sub -> (
      match av, cv with
      | x, Int k -> arith Sub x (Int (Int64.sub k 1L))
      | Int k, x -> arith Sub (Int (Int64.add k 1L)) x
      | _ -> arith Add (arith Sub av cv) (Int 1L))
  | Mul -> (
      match av, cv with
      | Int tagged, value | value, Int tagged ->
          (* k * (2x + 1) + (1 - k) is 2kx + 1 modulo 2^64. *)
          let factor = Int64.shift_right tagged 1 in
          let scaled =
            if factor > 0L && Int64.logand factor (Int64.pred factor) = 0L then
              arith Shl value (Int (Int64.of_int (Int64.trailing_zeros factor)))
            else arith Mul value (Int factor)
          in
          arith Add scaled (Int (Int64.sub 1L factor))
      | _ ->
          let ua = untag b av in
          let uc = untag b cv in
          let prod = emit_binop b "mul" Mul Long ua uc in
          retag b prod)
  | Div -> tagged_div_mod b Div av cv
  | Mod -> tagged_div_mod b Rem av cv
  | And ->
      emit_binop b "land" And Long av cv
  | Or ->
      emit_binop b "lor" Or Long av cv
  | Xor ->
      let x = emit_binop b "lxor" Xor Long av cv in
      emit_binop b "lxor_t" Or Long x (Int 1L)
  | Lsl -> shift "lsl" Shl (untag b av)
  | Asr -> shift "asr" Sar (untag b av)
  | Lsr ->
      let ua = emit_binop b "lsru" Shr Long av (Int 1L) in
      shift "lsr" Shr ua
  | Cmp cmp ->
      let raw = emit_cmp b "cmp" (cmp_of_ocaml cmp) Long av cv in
      retag b raw
  | Compare_ints ->
      let gt = emit_cmp b "cgt" Sgt Long av cv in
      let lt = emit_cmp b "clt" Slt Long av cv in
      retag b (emit_binop b "cdiff" Sub Long gt lt)
  | Isout ->
      let raw = emit_cmp b "isout" Ult Long av cv in
      retag b raw
  | Compare_floats -> compare_floats b av cv

let compile_unop hooks b (op : Anf.unop) (a : Anf.atom) : t =
  let av = compile_atom hooks b a in
  match op with
  | Neg ->
      emit_binop b "neg" Sub Long (Int 2L) av
  | Not ->
      emit_binop b "not" Sub Long (Int 4L) av
  | Offset k ->
      define_temp b "off" (fun dst -> Binop (Add, Long, dst, av, Int (Int64.mul (Int64.of_int k) 2L)))
  | Isint ->
      let bit = emit_binop b "isint" And Long av (Int 1L) in
      retag b bit
  | String_length ->
      let len = string_len_raw b av in
      retag b len
  | Array_length ->
      let len = array_len_raw b av in
      retag b len

let self_backedge b values =
  let values = match (poll_tick b) with
    | None -> values
    | Some tick ->
        let next = emit_binop b "poll_next" Add Word tick (Int 1L) in
        values @ [next]
  in
  jump_to_entry b values;
  unit_const

let rec apply hooks b tail (fn_atom : Anf.atom) (ap_args : Anf.atom list) : t =
  let is_self id = Option.exists (Ident.same id) (self b) in
  let compile_args () = List.map (compile_atom hooks b) ap_args in
  let apply_closure closure = Codegen_apply.closure b ~tail closure (compile_args ()) in
  match fn_atom with
  | Var id -> (
      match function_info_opt b id with
      | Some info when List.length ap_args = info.arity ->
          let prefix = if info.has_closure then [bound_value b id] else [] in
          let values = compile_args () in
          let call args =
            return_call b ~tail { fn = Global info.global; args = List.map (fun v -> Long, v) (prefix @ args) }
          in
          (match info.tag, tail, group_entry b id with
           | Some _, true, Some entry ->
               jump_to_tail_entry b entry (prefix @ values);
               unit_const
           | Some tag, _, _ -> call (Int tag :: pad_to info.group_arity values)
           | None, true, _ when is_self id -> self_backedge b values
           | None, _, _ -> call values)
      | Some info when List.length ap_args > info.arity ->
          let first_args, rest_args = split_at info.arity ap_args in
          (* The tail arguments remain in this frame while the known entry
             runs. They need shadowing only if that exact call can suspend.
             The returned closure still uses the generic application path. *)
          let rest_vals = List.map (compile_atom hooks b) rest_args in
          let shadow_tail = may_suspend b id in
          if shadow_tail then with_shadow_stack b (fun () -> shadow_push b rest_vals []);
          let clos_res = apply hooks b false fn_atom first_args in
          if shadow_tail then with_shadow_stack b (fun () -> shadow_pop b (List.length rest_vals) 0);
          let ex = emit_call b "oex" Long { fn = Global "ocamlcc_get_exn"; args = [] } in
          let lerr = fresh_label b "oapp_err" in
          let lok = fresh_label b "oapp_ok" in
          let ljoin = fresh_label b "oapp_join" in
          let has_ex = emit_cmp b "ohasex" Ne Long ex (Int 0L) in
          close_block b (Br (has_ex, lerr, lok));
          start_block b lerr;
          List.iter (call_value b "arc_release_val") rest_vals;
          let lerr_end = open_label b in
          close_block b (Jmp ljoin);
          start_block b lok;
          let final_v = Codegen_apply.closure b ~tail clos_res rest_vals in
          if block_is_open b then begin
            let lok_end = open_label b in
            close_block b (Jmp ljoin);
            start_block b ljoin;
            emit_phi b "oapp" Long [ (lerr_end, unit_const); (lok_end, final_v) ]
          end else begin
            start_block b ljoin;
            unit_const
          end
      | Some info ->
          apply_closure (if info.has_closure then bound_value b id else hooks.closure_value b id)
      | None -> apply_closure (compile_atom hooks b fn_atom))
  | _ -> apply_closure (compile_atom hooks b fn_atom)

let compile_ccall hooks b sym args =
  let dst = fresh_temp b "cc" in
  let cargs = List.map (fun a -> (Long, compile_atom hooks b a)) args in
  emit b (Call (Long, dst, { fn = Global sym; args = cargs }));
  dst

let compile_scalar_operand hooks b rep = function
  | Anf.Raw_scalar id -> bound_value b id
  | Boxed_scalar (Float f) when rep = Anf.Double_scalar && optimize b
      && Int64.bits_of_float f = 0L ->
      define_temp b "fzero" (fun dst -> Cast (Double, dst, Int 0L))
  | Boxed_scalar a as operand ->
      match rep with
      | Anf.Double_scalar -> load_double b (compile_atom hooks b a)
      | Integer_scalar kind ->
          match Anf.integer_literal kind operand with
          | Some bits when optimize b -> Int bits
          | _ -> unbox_bint b kind (compile_atom hooks b a)

let compile_native_ccall hooks b (prim : Primitive.description) args =
  let arg rep value =
    match Anf.native_scalar rep with
    | Some scalar ->
        scalar_type scalar, compile_scalar_operand hooks b scalar (Boxed_scalar value)
    | None ->
        let value = compile_atom hooks b value in
        Long, (if rep = Primitive.Untagged_immediate then untag b value else value)
  in
  let args = List.map2 arg prim.prim_native_repr_args args in
  let rep = prim.prim_native_repr_res in
  let ty = Option.fold ~none:Long ~some:scalar_type (Anf.native_scalar rep) in
  let dst =
    emit_call b "native_cc" ty { fn = Global (Primitive.native_name prim); args } in
  if rep = Primitive.Untagged_immediate then retag b dst else dst

let array_address b arr index =
  let offset = emit_binop b "aoff" Shl Long index (Int 3L) in
  emit_binop b "arrp" Add Long arr offset

let swap_bytes b ty steps value =
  let emit_bin name op lhs rhs =
    emit_binop b name op ty lhs rhs
  in
  List.fold_left (fun value (mask, width) ->
    let left_input = Option.fold ~none:value ~some:(fun mask ->
      emit_bin "bswap_mask" And value (Int mask)) mask in
    let left = emit_bin "bswap_left" Shl left_input (Int width) in
    let right = emit_bin "bswap_right" Shr value (Int width) in
    let right = Option.fold ~none:right ~some:(fun mask ->
      emit_bin "bswap_mask" And right (Int mask)) mask in
    emit_bin "bswap" Or left right) value steps

let compile_cexpr ?on_oob hooks b ~tail (ce : Anf.cexpr) : t =
  let array_access ?drop_on_oob ?result_type ~safe array index access =
    if safe then
      let index = index () in
      let length = array_len_raw b array in
      compile_bounds_guarded b ?on_oob ?drop_on_oob ?result_type index length access
    else access ()
  in
  let string_access ?result_type ~safe ~width string index access =
    if safe then
      let length = string_len_raw b string in
      compile_bytes_slice_bounds_guarded b ?on_oob ?result_type index length width access
    else access ()
  in
  let scalar = compile_scalar_operand hooks b in
  let scalar_binop rep lhs rhs emit =
    let lhs = scalar rep lhs in
    let rhs = scalar rep rhs in
    emit lhs rhs
  in
  match ce with
  | Atom a -> compile_atom hooks b a
  | LoopPollDue (index, start) ->
      let index = compile_untagged hooks b index in
      let phase = fresh_temp b "poll_phase" in
      (* Preserve the first check at an arbitrary loop start, in either
         direction. Only the low six bits of the distance are observed. *)
      let distance =
        match compile_untagged hooks b start with
        | Int 0L -> index
        | start ->
            emit_binop b "poll_distance" Sub Long index start
      in
      emit b (Binop (And, Long, phase, distance, Int 63L));
      let due = emit_cmp b "loop_poll_due" Eq Long phase (Int 0L) in
      retag b due
  | Binop (op, a, c) -> compile_binop hooks b op a c
  | IntSelect (op, a, c) ->
      let lhs = compile_atom hooks b a in
      let rhs = compile_atom hooks b c in
      let cmp = match op with Builtins.Min -> Cmp.Sle | Max -> Cmp.Sge in
      (* The signed ordering of tagged ints is the same as their value order. *)
      let choose_left = emit_cmp b "intcmp" cmp Long lhs rhs in
      let left = fresh_label b "intleft" in
      let right = fresh_label b "intright" in
      let join = fresh_label b "intjoin" in
      close_block b (Br (choose_left, left, right));
      start_block b left;
      close_block b (Jmp join);
      start_block b right;
      close_block b (Jmp join);
      start_block b join;
      emit_phi b "intsel" Long [ (left, lhs); (right, rhs) ]
  | Unop (op, a) -> compile_unop hooks b op a
  | MakeBlock (tag, scan, args) ->
      emit_block_alloc b scan tag (List.map (compile_atom hooks b) args)
  | AllocReuse (reuse, tag, scan, args) ->
      let primary = bound_value b reuse.primary in
      let fallback = Option.map (bound_value b) reuse.fallback in
      emit_block_alloc b ~reuse:(primary, fallback) scan tag (List.map (compile_atom hooks b) args)
  | MakeArray (kind, args) -> (
      let vs = List.map (compile_atom hooks b) args in
      let n = List.length vs in
      let store_words address_hint array =
        List.iteri (fun i value ->
          let address = ptr_offset b array (8 * i) address_hint in
          emit b (Store (Storel, value, address))) vs
      in
      match kind with
      | Lambda.Pfloatarray ->
          let arr = allocate_block b "farr" ~tag:arc_tag_float_array ~scan:0 ~bytes:(8 * n) in
          List.iteri
            (fun i v ->
              let d = load_double b v in
              let addr = ptr_offset b arr (8 * i) "farrp" in
              emit b (Store (Stored, d, addr));
              call_value b "arc_release_val" v)
            vs;
          mark_heap b arr
      | Lambda.Pgenarray when n > 0 ->
          let buf = fresh_temp b "gbuf" in
          emit_start_alloc b buf (8 * n);
          store_words "gbufp" buf;
          let arr =
            emit_call b "garr" Long { fn = Global "ocamlcc_gen_makearray";
                                      args = [Long, Int (Int64.of_int n); Long, buf] } in
          mark_heap b arr
      | Lambda.Pintarray | Paddrarray | Pgenarray ->
          let bytes = 8 * n in
          let arr =
            if kind = Lambda.Pintarray then
              emit_call b "arr" Long { fn = Global "ocamlcc_alloc_immediate_array";
                                       args = [Word, Int (Int64.of_int bytes)] }
            else allocate_block b "arr" ~tag:arc_tag_array ~scan:(min n 0xffff) ~bytes
          in
          store_words "arrp" arr;
          mark_heap b arr)
  | Field (i, kind, arg) ->
      let obj = compile_atom hooks b arg in
      (match kind with
       | Anf.Immediate_field -> load_field b obj i
       | Immutable_field ->
           let dst = load_field b obj i in
           emit_arc_if_heap b `Retain dst;
           dst
       | Mutable_field -> load_mutable b (ptr_offset b obj (8 * i) "fldp")
       | Loaned_field -> failwith "codegen: a loan must be bound by Let")
  | SetField (i, repr, arg, rhs) ->
      let obj = compile_atom hooks b arg in
      let v = compile_atom hooks b rhs in
      let addr = ptr_offset b obj (8 * i) "fldp" in
      (match repr with
      | Lambda.Immediate -> emit b (Store (Storel, v, addr))
      | Pointer -> store_mutable b addr v);
      unit_const
  | FloatField (i, arg) ->
      let obj = compile_atom hooks b arg in
      let addr = ptr_offset b obj (8 * i) "ffldp" in
      load_double b addr
  | SetFloatField (i, arg, rhs) | SetBoxedFloatField (i, arg, rhs) ->
      let obj = compile_atom hooks b arg in
      let d = compile_scalar_operand hooks b Double_scalar rhs in
      let addr = ptr_offset b obj (8 * i) "ffldp" in
      (match ce with
       | SetFloatField _ -> emit b (Store (Stored, d, addr))
       | _ -> call_void b "ocamlcc_store_boxed_float" [Long, addr; Double, d]);
      unit_const
  | OffsetRef (k, arg) ->
      let obj = compile_atom hooks b arg in
      let cur = emit_load b "refv" Loadl Long obj in
      let next =
        define_temp b "refn" (fun dst -> Binop (Add, Long, dst, cur, Int (Int64.mul (Int64.of_int k) 2L))) in
      emit b (Store (Storel, next, obj));
      unit_const
  | StringGet (safe, s, idx) ->
      let sv = compile_atom hooks b s in
      let ui = compile_untagged hooks b idx in
      let do_read () =
        let caddr = emit_binop b "strp" Add Long sv ui in
        let ch = emit_load b "chr" Loadub Long caddr in
        retag b ch
      in
      string_access ~safe ~width:1 sv ui do_read
  | BytesSet (safe, bs, idx, ch) ->
      let bsv = compile_atom hooks b bs in
      let ui = compile_untagged hooks b idx in
      let cv = compile_atom hooks b ch in
      let uc = untag b cv in
      let do_write () =
        let caddr = emit_binop b "strp" Add Long bsv ui in
        emit b (Store (Storeb, uc, caddr));
        unit_const
      in
      string_access ~safe ~width:1 bsv ui do_write
  | BytesGetN (safe, mode, bs, idx) ->
      let bsv = compile_atom hooks b bs in
      let ui = compile_untagged hooks b idx in
      let width, load, ty = match mode with
        | Uint16 -> 2, Loaduh, Long
        | Raw_word Word32 -> 4, Loadw, Word
        | Raw_word Word64 -> 8, Loadl, Long
      in
      let do_read () =
        let addr = emit_binop b "bgptr" Add Long bsv ui in
        let raw = emit_load b "bg" load ty addr in
        match mode with
        | Uint16 -> retag b raw
        | Raw_word _ -> raw
      in
      string_access ~result_type:ty ~safe ~width bsv ui do_read
  | BytesSetN (safe, bs, idx, word) ->
      let bsv = compile_atom hooks b bs in
      let ui = compile_untagged hooks b idx in
      let do_write () =
        let addr = emit_binop b "bsptr" Add Long bsv ui in
        let store, value = match word with
          | Uint16 v -> Storeh, compile_untagged hooks b v
          | Int32 v -> Storew, compile_scalar_operand hooks b (Integer_scalar Pint32) v
          | Int64 v -> Storel, compile_scalar_operand hooks b (Integer_scalar Pint64) v
        in
        emit b (Store (store, value, addr));
        unit_const
      in
      string_access ~safe ~width:(Anf.Byte_store.width word) bsv ui do_write
  | Bswap16 a ->
      let value = compile_untagged hooks b a in
      retag b (swap_bytes b Long [Some 0xffL, 8L] value)
  | BswapBint (kind, a) ->
      let value = unbox_bint b kind (compile_atom hooks b a) in
      let ty, steps = match kind with
        | Pint32 -> Word, [Some 0x00ff00ffL, 8L; None, 16L]
        | Pint64 | Pnativeint ->
            Long, [Some 0x00ff00ff00ff00ffL, 8L; Some 0x0000ffff0000ffffL, 16L; None, 32L]
      in
      box_bint b kind (swap_bytes b ty steps value)
  | ArrayGet (safe, kind, arr, idx) -> (
      let av = compile_atom hooks b arr in
      match kind with
      | Generic_array ->
          let read () =
            let iv = compile_atom hooks b idx in
            emit_call b "gavel" Long { fn = Global "ocamlcc_gen_array_get";
                                        args = [Long, Int 0L; Long, av; Long, iv] }
          in
          array_access ~safe av (fun () -> compile_untagged hooks b idx) read
      | Addr_array | Int_array ->
          let ui = compile_untagged hooks b idx in
          let do_read () =
            let eaddr = array_address b av ui in
            if kind = Addr_array then load_mutable b eaddr
            else emit_load b "avel" Loadl Long eaddr
          in
          array_access ~safe av (fun () -> ui) do_read)
  | ArraySet (safe, kind, arr, idx, v) -> (
      let av = compile_atom hooks b arr in
      let vv = compile_atom hooks b v in
      match kind with
      | Generic_array ->
          let write () =
            let iv = compile_atom hooks b idx in
            let _ = emit_call b "gaset" Long {
              fn = Global "ocamlcc_gen_array_set";
              args = [Long, Int 0L; Long, av; Long, iv; Long, vv] } in
            unit_const
          in
          array_access ~safe ~drop_on_oob:vv av (fun () -> compile_untagged hooks b idx) write
      | Int_array | Addr_array ->
          let ui = compile_untagged hooks b idx in
          let do_write () =
            if kind = Int_array then begin
              let eaddr = array_address b av ui in
              emit b (Store (Storel, vv, eaddr))
            end else begin
              let iv = compile_atom hooks b idx in
              call_void b "ocamlcc_addr_array_set" [Long, av; Long, iv; Long, vv]
            end;
            unit_const
          in
          let drop_on_oob = if kind = Int_array then None else Some vv in
          array_access ~safe ?drop_on_oob av (fun () -> ui) do_write)
  | CreateBytes len ->
      let lv = compile_atom hooks b len in
      let ul = untag b lv in
      emit_call b "bytes" Long { fn = Global "arc_alloc_bytes"; args = [ (Long, ul) ] }
  | MakeArrayInit (len, init) ->
      let lv = compile_atom hooks b len in
      let iv = compile_atom hooks b init in
      let ul = untag b lv in
      emit_call b "arr" Long { fn = Global "arc_alloc_array"; args = [ (Long, ul); (Long, iv) ] }
  | Builtin (symbol, arg_kind, arg) ->
      let v = compile_atom hooks b arg in
      let args = match arg_kind with
        | Builtins.Int_arg -> [Long, untag b v]
        | Builtins.String_arg -> [Long, v; Long, string_len_raw b v]
      in
      call_void b symbol args;
      unit_const
  | ScalarLoad (access, arr, indices) ->
      let args = List.map (fun a -> Long, compile_atom hooks b a) (arr :: indices) in
      load_bigarray b access args
  | ScalarValue (rep, value) -> compile_scalar_operand hooks b rep value
  | BoxScalar (rep, value) ->
      let raw = compile_scalar_operand hooks b rep value in
      (match rep with
      | Double_scalar -> box_double b raw
      | Integer_scalar kind -> box_bint b kind raw)
  | FloatArrayGet (safe, arr, index) ->
      let av = compile_atom hooks b arr in
      let idx = compile_untagged hooks b index in
      let load () = load_double b (array_address b av idx) in
      array_access ~safe ~result_type:Double av (fun () -> idx) load
  | FloatArraySet (safe, arr, index, value) ->
      let av = compile_atom hooks b arr in
      let idx = compile_untagged hooks b index in
      let store () =
        let v = compile_scalar_operand hooks b Double_scalar value in
        emit b (Store (Stored, v, array_address b av idx));
        unit_const
      in
      array_access ~safe av (fun () -> idx) store
  | FloatOfInt value -> float_of_int b (compile_atom hooks b value)
  | IntOfFloat value -> int_of_float b (compile_scalar_operand hooks b Double_scalar value)
  | FloatSign (op, value) -> float_sign b op (compile_scalar_operand hooks b Double_scalar value)
  | FloatCompare (op, lhs, rhs) ->
      scalar_binop Double_scalar lhs rhs (float_compare b op)
  | FloatBinop (op, lhs, rhs) ->
      scalar_binop Double_scalar lhs rhs (float_binop b op)
  | FloatMath (sym, args) ->
      let cargs = List.map (fun a -> Double, scalar Double_scalar a) args in
      emit_call b "fmath" Double { fn = Global sym; args = cargs }
  | IntegerBinop (kind, op, lhs, rhs) ->
      scalar_binop (Integer_scalar kind) lhs rhs (integer_binop b kind op)
  | IntegerCompare (kind, relation, lhs, rhs) ->
      scalar_binop (Integer_scalar kind) lhs rhs (integer_compare b kind relation)
  | IntegerOfInt (kind, value) ->
      integer_of_int b kind (compile_atom hooks b value)
  | IntOfInteger (kind, value) ->
      let raw = compile_scalar_operand hooks b (Integer_scalar kind) value in
      int_of_integer b kind raw
  | IntegerConvert (src, dst, value) ->
      let raw = compile_scalar_operand hooks b (Integer_scalar src) value in
      convert_integer b src dst raw
  | IntegerNeg (kind, value) ->
      let rep = Anf.Integer_scalar kind in
      let value = compile_scalar_operand hooks b rep value in
      integer_neg b kind value
  | IntegerShift (kind, op, value, count) ->
      let value = compile_scalar_operand hooks b (Integer_scalar kind) value in
      let count = compile_atom hooks b count in
      integer_shift b kind op value count
  | ScalarStore (access, arr, indices, value) ->
      let args = List.map (fun a -> Long, compile_atom hooks b a) (arr :: indices) in
      let rep = Option.get (Anf.scalar_rep access.kind) in
      let v = compile_scalar_operand hooks b rep value in
      store_bigarray b access args rep v
  | BigarrayAccess (access, args) ->
      let op = match access.operation with `Get -> "get" | `Set -> "set" in
      compile_ccall hooks b (Printf.sprintf "caml_ba_%s_%d" op access.rank) args
  | PollFinalizers -> failwith "codegen: missing cleanup for finalizer poll"
  | Ccall (sym, args) -> compile_ccall hooks b sym args
  | NativeCcall ({ primitive; _ }, args) -> compile_native_ccall hooks b primitive args
  | DirectApp (target, args) ->
      let symbol = Option.fold ~none:target.symbol ~some:fst target.borrowed_entry in
      let args = List.map (fun a -> Long, compile_atom hooks b a) args in
      return_call b ~tail { fn = Global symbol; args }
  | ScalarApp (fn, sig_, sargs) ->
      let info = function_info b fn in
      let prefix = if info.has_closure then [ Long, bound_value b fn ] else [] in
      let cargs =
        List.map (function
          | Anf.Boxed_arg a -> Long, compile_atom hooks b a
          | Scalar_arg (rep, op) -> scalar_type rep, compile_scalar_operand hooks b rep op)
          sargs
      in
      let retty = Option.fold ~none:Long ~some:scalar_type sig_.return_rep in
      emit_call b "scall" retty { fn = Global info.global; args = prefix @ cargs }
  | DirectScalarApp (_target, symbol, sig_, sargs) ->
      let cargs =
        List.map (function
          | Anf.Boxed_arg a -> Long, compile_atom hooks b a
          | Scalar_arg (rep, op) -> scalar_type rep, compile_scalar_operand hooks b rep op)
          sargs
      in
      let retty = Option.fold ~none:Long ~some:scalar_type sig_.return_rep in
      emit_call b "dscall" retty { fn = Global symbol; args = cargs }
  | ImportDependency _ -> unit_const
  | GetGlobal mod_name ->
      let gsym = "ocamlcc_global_" ^ sanitize mod_name in
      let gv = emit_load b "glob" Loadl Long (Global gsym) in
      call_value b "arc_retain_val" gv;
      gv
  | StoreModuleSlot (id, atom) ->
      let name = module_slot b id in
      add_data b { name; export = false; align = Some 8; items = [D_long 0L] };
      let value = compile_atom hooks b atom in
      emit b (Store (Storel, value, Global name));
      unit_const
  | App (fn, args) -> apply hooks b tail fn args
  | KeepAlive _ -> unit_const
  | Recur (_, args) ->
      self_backedge b (List.map (compile_atom hooks b) args)
  | Fun _ -> failwith "codegen: Fun must be bound by Let"
  | ReadScalarSlot (rep, id) ->
      let slot = mutable_slot b id in
      (match rep with
      | Double_scalar -> load_double b slot
      | Integer_scalar kind -> unbox_bint b kind slot)
  | AssignScalar (id, rep, value) ->
      let slot = mutable_slot b id in
      let value = compile_scalar_operand hooks b rep value in
      emit b (Store (scalar_store (scalar_type rep), value, slot));
      forget_heap_slot b id;
      unit_const
  | Assign (id, rhs) | AssignImm (id, rhs) -> (
      let v = compile_atom hooks b rhs in
      match mutable_slot_opt b id with
      | Some slot ->
          (match ce with
          | AssignImm _ -> emit b (Store (Storel, v, slot))
          | _ ->
              let old_v = emit_load b "oldm" Loadl Long slot in
              emit b (Store (Storel, v, slot));
              call_value b "arc_release_val" old_v);
          forget_heap_slot b id;
          unit_const
      | None ->
          failwith
            (Printf.sprintf "codegen: assignment to non-mutable %s"
               (sanitize (Ident.name id))))

let zero_for_ty b = function
  | Long -> unit_const
  | Word -> Int 0L
  | Double -> define_temp b "fzero" (fun dst -> Cast (Double, dst, Int 0L))

let emit_unwind b : t =
  (match try_handler b with
  | Some lcatch -> close_block b (Jmp lcatch)
  | None when in_initializer b ->
      call_void b "ocamlcc_uncaught_exception" [];
      close_block b Hlt
  | None -> close_block b (Ret (Some (zero_for_ty b (return_ty b)))));
  unit_const

let with_dereferenced_receiver b (ce : Anf.cexpr) f =
  let receiver =
    match ce with
    | Field (_, _, obj) | SetField (_, _, obj, _) | FloatField (_, obj)
    | SetFloatField (_, obj, _) | StringGet (_, obj, _)
    | BytesSet (_, obj, _, _) | BytesGetN (_, _, obj, _)
    | BytesSetN (_, obj, _, _) | ArrayGet (_, _, obj, _)
    | ArraySet (true, _, obj, _, _)
    | ArraySet (false, Int_array, obj, _, _)
    | FloatArrayGet (_, obj, _) | FloatArraySet (_, obj, _, _)
    | Unop ((String_length | Array_length), obj) -> Some obj
    | _ -> None
  in
  match receiver with
  | Some (Anf.Var id) ->
      (match bound_value_opt b id with
      | Some value -> with_known_heap b value f
      | None -> f ())
  | Some (Anf.MutVar slot) -> with_heap_slot b slot f
  | _ -> f ()

(* Keep each emitter's temporaries in its own frame. A recursive walk of a
   large ANF function can keep thousands of these continuations active. *)
module Join = struct
  type t = {
    label : string;
    result : Qbe_il.t;
    ty : Qbe_il.ty;
    mutable predecessors : (string * Qbe_il.t) list;
  }

  let create b ty label value =
    let label = fresh_label b label in
    let result = fresh_temp b value in
    { label; result; ty; predecessors = [] }

  let branch b join result =
    if block_is_open b then begin
      join.predecessors <- (open_label b, result) :: join.predecessors;
      close_block b (Jmp join.label)
    end

  let finish ?(empty = unit_const) b join =
    match join.predecessors with
    | [] -> empty
    | predecessors ->
        start_block b join.label;
        emit b (Phi (join.ty, join.result, List.rev predecessors));
        join.result
end

let emit_cases b ~prefix ~exhaustive ~fallback ~branch ~emit_arm =
  let rec go = function
    | [] -> close_block b (Jmp fallback)
    | [(_, arm)] when exhaustive ->
        let label = fresh_label b (prefix ^ "arm") in
        close_block b (Jmp label);
        start_block b label;
        emit_arm arm
    | (key, arm) :: rest ->
        let label = fresh_label b (prefix ^ "arm") in
        let next = fresh_label b (prefix ^ "next") in
        branch key label next;
        start_block b label;
        emit_arm arm;
        start_block b next;
        go rest
  in
  go

let trace_caller b id =
  Option.iter (call_value b "ocamlcc_trace_caller") (trace_site b ~is_raise:false id)

(* Consecutive immutable loads may consume their owner in one operation.
   Require exactly one load of each index in a prefix, in either direction.
   No user code, cleanup, or suspension can separate the loads and drop. *)
let take_fields owner first_id first body =
  let step = if first = 0 then 1 else -1 in
  let rec gather index fields = function
    | Anf.Let (id, Field (i, Immutable_field, Var base), rest)
      when i = index && i >= 0 && Ident.same owner base ->
        gather (index + step) ((id, i) :: fields) rest
    | Release (base, rest) when Ident.same owner base ->
        finish index fields None rest
    | DropReuse (base, tok, rest) when Ident.same owner base ->
        finish index fields (Some tok) rest
    | _ -> None
  and finish index fields token rest =
    if first = 0 || index = -1 then
      Some (List.rev fields, token, rest)
    else None
  in
  gather (first + step) [first_id, first] body

let rec compile_aexpr hooks b (tail : bool) (e : Anf.aexpr) : t =
  match e with
  | Halt a -> compile_atom hooks b a
  | HaltScalar id -> bound_value b id
  | Let (id, Fun lf, body) ->
      hooks.compile_fun_binding (compile_aexpr hooks) b tail id lf body
  | Let (id, ((App _ | DirectApp _) as ce), Halt (Var v)) when tail && Ident.same id v ->
      emit_loc b id;
      compile_bound_cexpr hooks b ~tail:true ce
  | Let (id, PollFinalizers, CheckExn (exception_kind, on_err, on_ok)) ->
      compile_finalizer_poll hooks b tail id exception_kind on_err on_ok
  | Let (id, (Field (i, Loaned_field, owner) as ce), body) ->
      emit_loc b id;
      let owner = compile_atom hooks b owner in
      let value, reference = load_loan b (ptr_offset b owner (8 * i) "fldp") in
      with_value b id value (fun () -> with_loan b id reference (fun () ->
        with_dereferenced_receiver b ce (fun () -> compile_aexpr hooks b tail body)))
  (* A loan gives up only the reference that it may hold. *)
  | Let (id, (Field (i, Immutable_field, Var owner) as ce), body)
    when loan_reference b owner = None ->
      (match take_fields owner id i body with
       | None -> compile_let hooks b tail id ce body
       | Some (fields, token, rest) ->
           compile_field_transfer hooks b tail owner fields token rest)
  | Let (id, (StringGet (true, _, _) | BytesSet (true, _, _, _)
            | BytesGetN (true, _, _, _) | BytesSetN (true, _, _, _)
            | ArrayGet (true, _, _, _) | ArraySet (true, _, _, _, _)
            | FloatArrayGet (true, _, _) | FloatArraySet (true, _, _, _) as ce),
      CheckExn (_, on_err, on_ok)) ->
      compile_checked_access hooks b tail id ce on_err on_ok
  | Let (id, ce, body) ->
      compile_let hooks b tail id ce body
  | MutLet (id, ce, body) ->
      compile_mutable_let hooks b tail id ce body
  | LetJoin (id, rhs, body) ->
      compile_join hooks b tail id rhs body
  | LetRec (bindings, body) ->
      hooks.compile_letrec (compile_aexpr hooks) b tail bindings body
  | If (cond, th, el) -> compile_if hooks b tail Long cond th el
  | ScalarIf (rep, cond, th, el) -> compile_if hooks b false (scalar_type rep) cond th el
  | Switch (scrut, sw) -> compile_switch hooks b tail scrut sw
  | StringSwitch (scrut, cases, fail) ->
      compile_stringswitch hooks b tail scrut cases fail
  | StaticCatch (body, id, binders, handler, result_rep) ->
      let result_ty = Option.fold ~none:Long ~some:scalar_type result_rep in
      staticcatch hooks b tail result_ty id binders body handler
  | StaticRaise (id, args) ->
      jump_static_handler b id (fun () -> List.map (compile_atom hooks b) args);
      unit_const
  | While (cond, body) ->
      compile_while hooks b cond body
  | For (id, start_a, stop_a, dir, body) ->
      compile_for hooks b id start_a stop_a dir body
  | Retain (id, body) ->
      let v = compile_atom hooks b (Var id) in
      emit_arc_if_heap b `Retain v;
      compile_aexpr hooks b tail body
  | (Release _ | ReleaseMut _) as cleanup ->
      compile_releases hooks b tail cleanup
  | DropReuse (v_id, tok_id, body) ->
      compile_drop_reuse hooks b tail v_id tok_id body
  | FreeReuse (tok_id, body) ->
      let tok = bound_value b tok_id in
      call_value b "arc_free_reuse" tok;
      compile_aexpr hooks b tail body
  | ShadowPush (vars, muts, rtoks, body) ->
      compile_shadow_push hooks b tail vars muts rtoks body
  | ShadowPop (n_vals, n_reuse, body) ->
      if n_vals > 0 || n_reuse > 0 then
        with_shadow_stack b (fun () -> shadow_pop b n_vals n_reuse);
      compile_aexpr hooks b tail body
  | Unwind -> emit_unwind b
  | Raise (kind, site, a) ->
      emit_loc b site;
      let v = compile_atom hooks b a in
      let set_exn = match kind with
        | Lambda.Raise_regular -> "ocamlcc_set_exn"
        | Raise_reraise -> "ocamlcc_reraise"
        | Raise_notrace -> "ocamlcc_raise_notrace"
      in
      call_value b set_exn v;
      Option.iter (call_value b "ocamlcc_trace_caller") (trace_site b ~is_raise:true site);
      emit_unwind b
  | CheckExn (exception_kind, on_err, on_ok) ->
      compile_check_exn hooks b exception_kind on_err (fun () -> compile_aexpr hooks b tail on_ok)
  | TryWith (body, exn_id, handler) ->
      compile_try_with hooks b tail body exn_id handler

and[@inline never] compile_finalizer_poll hooks b tail id exception_kind on_err on_ok =
  let done_ = fresh_label b "finalizers_done" in
  emit_finalizer_poll b done_;
  ignore (compile_check_exn hooks b exception_kind on_err (fun () ->
    close_block b (Jmp done_);
    unit_const));
  start_block b done_;
  with_shadowed_vars b [id] (fun () ->
    bind_value b id unit_const;
    compile_aexpr hooks b tail on_ok)

and[@inline never] compile_checked_access hooks b tail id ce on_err on_ok =
  emit_loc b id;
  let on_oob () =
    trace_caller b id;
    ignore (compile_aexpr hooks b tail on_err)
  in
  let value = compile_cexpr ~on_oob hooks b ~tail:false ce in
  with_value b id value (fun () ->
    with_dereferenced_receiver b ce (fun () -> compile_aexpr hooks b tail on_ok))

and[@inline never] compile_field_transfer hooks b tail owner fields token rest =
  let obj = compile_atom hooks b (Var owner) in
  with_shadowed_vars b (List.map fst fields) (fun () ->
    List.iter (fun (id, i) ->
      emit_loc b id;
      bind_value b id (load_field b obj i)) fields;
    let n = Int64.of_int (List.length fields) in
    let reuse = if Option.is_some token then 1L else 0L in
    let tok = emit_call b "rtok" Long
        { fn = Global "arc_take_fields"; args = [Long, obj; Word, Int n; Word, Int reuse] } in
    let continue () = compile_aexpr hooks b tail rest in
    match token with None -> continue () | Some id -> with_value b id tok continue)

and[@inline never] compile_let hooks b tail id ce body =
  emit_loc b id;
  let frame = match ce with
    | App _ | DirectApp _ | ScalarApp _ | DirectScalarApp _ | Ccall _ | NativeCcall _ ->
        trace_site b ~is_raise:false id
    | _ -> None
  in
  Option.iter (call_value b "ocamlcc_trace_push") frame;
  let v = compile_bound_cexpr hooks b ~tail:false ce in
  if not (block_is_open b) then unit_const
  else with_value b id v (fun () ->
      (match frame with
       | Some _ -> call_void b "ocamlcc_trace_pop" []
       | None ->
           if Arc_analysis.operation_can_raise ~finalizers:true Ident.Map.empty Ident.Set.empty ce then
             trace_caller b id);
      match ce, body with
      | (CreateBytes _ | MakeArrayInit _), CheckExn (_, on_err, on_ok) ->
          (* Checked allocators return a tagged failure value on error. *)
          compile_check_exn hooks b Anf.May_raise on_err (fun () ->
              with_known_heap b v (fun () -> compile_aexpr hooks b tail on_ok))
      | _ -> with_dereferenced_receiver b ce (fun () -> compile_aexpr hooks b tail body))

and[@inline never] compile_mutable_let hooks b tail id ce body =
  emit_loc b id;
  let v = compile_cexpr hooks b ~tail:false ce in
  let slot = fresh_temp b "mslot" in
  emit_start_alloc b slot 8;
  let store = match ce with
    | ScalarValue (rep, _) -> scalar_store (scalar_type rep)
    | _ -> Storel in
  emit b (Store (store, v, slot));
  bind_slot b id slot;
  let res = with_dereferenced_receiver b ce (fun () ->
    compile_aexpr hooks b tail body) in
  forget_slot b id;
  res

and[@inline never] compile_join hooks b tail id rhs body =
  emit_loc b id;
  let v = compile_aexpr hooks b false rhs in
  forget_heap_slots b;
  if not (block_is_open b) then unit_const
  else with_value b id v (fun () -> compile_aexpr hooks b tail body)

and[@inline never] compile_while hooks b cond body =
  forget_heap_slots b;
  let lcond = fresh_label b "wcond" in
  close_block b (Jmp lcond);
  start_block b lcond;
  let cv_tagged = compile_aexpr hooks b false cond in
  if block_is_open b then begin
    let lbody = fresh_label b "wbody" in
    let ldone = fresh_label b "wdone" in
    let cv = emit_cmp b "wcmp" Ne Long cv_tagged (Int 1L) in
    close_block b (Br (cv, lbody, ldone));
    start_block b lbody;
    ignore (compile_aexpr hooks b false body);
    if block_is_open b then close_block b (Jmp lcond);
    start_block b ldone
  end;
  unit_const

and[@inline never] compile_for hooks b id start_a stop_a dir body =
  let sv = compile_untagged hooks b start_a in
  let ev = compile_untagged hooks b stop_a in
  forget_heap_slots b;
  let enter_op, cont_op, step =
    match dir with
    | Asttypes.Upto -> (Cmp.Sle, Cmp.Slt, 1L)
    | Asttypes.Downto -> (Cmp.Sge, Cmp.Sgt, -1L)
  in
  let enter = emit_cmp b "forenter" enter_op Long sv ev in
  let lpre = open_label b in
  let lbody = fresh_label b "fbody" in
  let lstep = fresh_label b "fstep" in
  let lnext = fresh_label b "fnext" in
  let ldone = fresh_label b "fdone" in
  let iv = fresh_temp b "fori" in
  let next_i = fresh_temp b "forn" in
  close_block b (Br (enter, lbody, ldone));
  start_block b lbody;
  emit b (Phi (Long, iv, [ (lpre, sv); (lnext, next_i) ]));
  emit_loc b id;
  with_untagged_index b id iv
    (fun () -> ignore (compile_aexpr hooks b false body));
  if block_is_open b then close_block b (Jmp lstep);
  start_block b lstep;
  let more = emit_cmp b "formore" cont_op Long iv ev in
  close_block b (Br (more, lnext, ldone));
  start_block b lnext;
  emit b (Binop (Add, Long, next_i, iv, Int step));
  close_block b (Jmp lbody);
  start_block b ldone;
  unit_const

and[@inline never] compile_releases hooks b tail cleanup =
  let rec ends_in_raise = function
    | Anf.Release (_, body) | ReleaseMut (_, body) -> ends_in_raise body
    | Raise _ | Unwind -> true
    | _ -> false
  in
  let rec emit_releases = function
    | Anf.Release (id, body) ->
        (match loan_reference b id with
         | Some reference -> release_loan b reference
         | None -> emit_arc_if_heap b `Release (compile_atom hooks b (Var id)));
        emit_releases body
    | ReleaseMut (id, body) ->
        (match mutable_slot_opt b id with
        | Some _ ->
            emit_arc_if_heap b `Release (compile_atom hooks b (MutVar id))
        | None -> ());
        emit_releases body
    | rest -> rest
  in
  let body =
    if not (compact_arc b) && ends_in_raise cleanup
    then with_compact_arc b (fun () -> emit_releases cleanup)
    else emit_releases cleanup
  in
  compile_aexpr hooks b tail body

and[@inline never] compile_drop_reuse hooks b tail v_id tok_id body =
  let v = compile_atom hooks b (Var v_id) in
  let tok = emit_call b "rtok" Long { fn = Global "arc_drop_reuse"; args = [ (Long, v) ] } in
  with_value b tok_id tok (fun () -> compile_aexpr hooks b tail body)

and[@inline never] compile_shadow_push hooks b tail vars muts rtoks body =
  if vars <> [] || muts <> [] || rtoks <> [] then
    with_shadow_stack b (fun () ->
        let values = List.map (fun id ->
          Option.value ~default:(compile_atom hooks b (Var id)) (loan_reference b id)) vars in
        let mutable_values = List.map (fun mid ->
          define_temp b "shmut" (fun dst -> Load (Loadl, Long, dst, mutable_slot b mid))) muts in
        let tokens = List.map (bound_value b) rtoks in
        shadow_push b (values @ mutable_values) tokens);
  compile_aexpr hooks b tail body

and[@inline never] compile_try_with hooks b tail body exn_id handler =
  let lcatch = fresh_label b "catch" in
  let join = Join.create b Long (if tail then "ret" else "tryj")
      (if tail then "res" else "tryv") in
  let bv = with_try_handler b lcatch (fun () -> compile_aexpr hooks b tail body) in
  Join.branch b join bv;
  start_block b lcatch;
  let ex = emit_call b "exn" Long { fn = Global "ocamlcc_get_exn"; args = [] } in
  call_value b "ocamlcc_set_exn" (Int 0L);
  let hv = with_value b exn_id ex (fun () -> compile_aexpr hooks b tail handler) in
  Join.branch b join hv;
  Join.finish b join

and compile_bound_cexpr hooks b ~tail = function
  | DirectApp ({ inline_leaf = Some lf; _ }, args) -> inline_leaf hooks b lf args
  | ce -> compile_cexpr hooks b ~tail ce

and inline_leaf hooks b (lf : Anf.lfunction) args =
  let args = List.map (compile_atom hooks b) args in
  let rec bindings ids = function
    | Anf.Let (id, _, body) -> bindings (id :: ids) body
    | LetJoin (id, lhs, rhs) -> bindings (bindings (id :: ids) lhs) rhs
    | If (_, yes, no) -> bindings (bindings ids yes) no
    | Halt _ -> ids
    | _ -> assert false
  in
  let params = List.map fst lf.params in
  with_shadowed_vars b (bindings params lf.body) (fun () ->
    List.iter2 (bind_value b) params args;
    compile_aexpr hooks b false lf.body)

and compile_check_exn hooks b exception_kind on_err on_ok =
  let lerr = fresh_label b "exn_err" in
  let lok = fresh_label b "exn_ok" in
  let guard symbol =
    let active = fresh_temp b "exn_active" in
    let lcheck = fresh_label b "exn_check" in
    emit b (Load (Loadw, Word, active, Global symbol));
    close_block b (Br (active, lcheck, lok));
    start_block b lcheck
  in
  if exception_kind = Anf.Finalizer_raise then
    guard "ocamlcc_automatic_finalizer_raised"
  else
    guard "ocamlcc_exn_active";
  let ex = fresh_temp b "exchk" in
  emit b (Call (Long, ex, { fn = Global "ocamlcc_get_exn"; args = [] }));
  let has_ex = emit_cmp b "hasex" Ne Long ex (Int 0L) in
  close_block b (Br (has_ex, lerr, lok));
  start_block b lerr;
  with_compact_arc b (fun () -> ignore (compile_aexpr hooks b false on_err));
  if block_is_open b then ignore (emit_unwind b);
  start_block b lok;
  on_ok ()

and compile_if hooks b tail result_ty (cond : Anf.atom) th el =
  let v = compile_atom hooks b cond in
  let cv = emit_cmp b "cond" Ne Long v (Int 1L) in
  let lthen = fresh_label b "then" in
  let lelse = fresh_label b "else" in
  close_block b (Br (cv, lthen, lelse));
  let join = Join.create b result_ty (if tail then "ret" else "join")
      (if tail then "res" else "if") in
  start_block b lthen;
  Join.branch b join (compile_aexpr hooks b tail th);
  start_block b lelse;
  Join.branch b join (compile_aexpr hooks b tail el);
  Join.finish ~empty:join.result b join

and compile_switch hooks b tail (scrut : Anf.atom) (sw : Anf.switch_cases) =
  let sv = compile_atom hooks b scrut in
  let lfail = fresh_label b "swfail" in
  let result_ty = Option.fold ~none:Long ~some:scalar_type sw.result_rep in
  let join = Join.create b result_ty (if tail then "swret" else "swjoin") "sw" in
  let emit_arm arm = Join.branch b join (compile_aexpr hooks b tail arm) in
  let emit_chain scrut_val =
    let branch k arm next =
      let c = emit_cmp b "swcmp" Eq Long scrut_val (Int k) in
      close_block b (Br (c, arm, next))
    in
    emit_cases b ~prefix:"sw" ~exhaustive:(Option.is_none sw.fail)
      ~fallback:lfail ~branch ~emit_arm
  in
  let const_cases = List.map (fun (k, arm) -> (tag_int k, arm)) sw.consts in
  let block_cases =
    List.map (fun (t, arm) -> (Int64.of_int t, arm)) sw.blocks
  in
  let emit_block_switch () =
    let taddr = emit_binop b "taddr" Sub Long sv (Int 12L) in
    let tag = emit_load b "tag" Loaduh Long taddr in
    emit_chain tag block_cases
  in
  (match (const_cases, block_cases) with
  | _ :: _, _ :: _ ->
      let isint = emit_binop b "isint" And Long sv (Int 1L) in
      let lconsts = fresh_label b "swconsts" in
      let lblocks = fresh_label b "swblocks" in
      close_block b (Br (isint, lconsts, lblocks));
      start_block b lconsts;
      emit_chain sv const_cases;
      start_block b lblocks;
      emit_block_switch ()
  | _ :: _, [] -> emit_chain sv const_cases
  | [], _ :: _ ->
      if sw.fail <> None then begin
        let isint = emit_binop b "isint" And Long sv (Int 1L) in
        let lblocks = fresh_label b "swblocks" in
        close_block b (Br (isint, lfail, lblocks));
        start_block b lblocks
      end;
      emit_block_switch ()
  | [], [] -> close_block b (Jmp lfail));
  (match sw.fail with
  | Some fail ->
      start_block b lfail;
      emit_arm fail
  | None -> ());
  Join.finish b join

and compile_stringswitch hooks b tail (scrut : Anf.atom) cases fail =
  let sv = compile_atom hooks b scrut in
  let slen = string_len_raw b sv in
  let lfail = fresh_label b "ssfail" in
  let join = Join.create b Long (if tail then "ssret" else "ssjoin") "ss" in
  let emit_arm arm = Join.branch b join (compile_aexpr hooks b tail arm) in
  let branch lit larm lnext =
    let lit_len = Int (Int64.of_int (String.length lit)) in
    let eq_len = emit_cmp b "sslen" Eq Long slen lit_len in
    if lit = "" then close_block b (Br (eq_len, larm, lnext))
    else begin
      let lchk = fresh_label b "sschk" in
      close_block b (Br (eq_len, lchk, lnext));
      start_block b lchk;
      let lit_ptr = static_payload_ptr b "sslit" (string_data b lit) in
      let equal = emit_call b "sseq" Long {
        fn = Global "ocamlcc_bulk_equal_bytes"; args = [Long, sv; Long, lit_ptr] } in
      let matches = emit_cmp b "ssmatch" Ne Long equal unit_const in
      close_block b (Br (matches, larm, lnext))
    end
  in
  emit_cases b ~prefix:"ss" ~exhaustive:(Option.is_none fail)
    ~fallback:lfail ~branch ~emit_arm cases;
  Option.iter (fun arm -> start_block b lfail; emit_arm arm) fail;
  Join.finish b join

and staticcatch hooks b tail result_ty id binder_idents body handler =
  let handler_label = fresh_label b "catch" in
  let v, sites =
    with_static_handler b id handler_label (fun () -> compile_aexpr hooks b tail body)
  in
  let join = Join.create b result_ty "catchjoin" "catch" in
  Join.branch b join v;
  if sites <> [] then begin
    start_block b handler_label;
    List.iteri
      (fun idx bid ->
        let bt = fresh_temp b "henv" in
        let args =
          List.map
            (fun (lbl, vs) ->
              match List.nth_opt vs idx with
              | Some v -> (lbl, v)
              | None -> (lbl, unit_const))
            sites
        in
        emit b (Phi (Long, bt, args));
        bind_value b bid bt)
      binder_idents;
    let hv = compile_aexpr hooks b tail handler in
    List.iter (fun bid -> forget_value b bid) binder_idents;
    Join.branch b join hv
  end;
  Join.finish b join
