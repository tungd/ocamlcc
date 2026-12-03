(* Closure application and native tail dispatch. *)

open Codegen_ctx
open Qbe_il

let long_args = List.map (fun value -> Long, value)

let application_vector b values =
  let args = fresh_temp b "argv" in
  emit_start_alloc b args (8 * List.length values);
  List.iteri (fun index value ->
      let slot = ptr_offset b args (8 * index) "argp" in
      emit b (Store (Storel, value, slot))) values;
  args

let emit_closure_jump b clos args =
  let code = emit_load b "clos_code" Loadl Long clos in
  close_block b (Tail_call { fn = code; args = long_args (clos :: args) })

let call_closure b clos_val (arg_vals : t list) : t =
  let n = List.length arg_vals in
  let dst = fresh_temp b "capp" in
  let call_helper sym args =
    emit b (Call (Long, dst, { fn = Global sym; args = long_args (clos_val :: args) }));
    dst
  in
  match n with
  | 0 -> clos_val
  | 1 | 2 | 3 | 4 -> call_helper (Printf.sprintf "ocamlcc_apply%d_raw" n) arg_vals
  | _ ->
      let arr = application_vector b arg_vals in
      call_helper "ocamlcc_apply_n_raw" [Int (Int64.of_int n); arr]

(* Runtime slow application can finish immediately or prepare a saturated
   call. Load its outgoing values while the scratch buffers are still live. *)
let tail_apply_entry b arity =
  tail_apply_helper b arity (fun name ->
    with_fn_state b ~self:None ~entry_label:"start" ~in_init:false
      ~incoming_arity:(arity + 1) (fun () ->
      start_block b "start";
      let clos = fresh_name b "clos" in
      let params = List.init arity (fun _ -> fresh_name b "arg") in
      let argv = application_vector b (List.map (fun name -> Temp name) params) in
      let max_arity = max_tailcall_args b - 1 in
      let pending = fresh_temp b "pending_call" in
      emit_start_alloc b pending (8 * (max_arity + 2));
      let result =
        define_temp b "apply_result" (fun dst -> Call (Long, dst, {
        fn = Global "ocamlcc_prepare_tail_call";
        args = long_args [Temp clos; Int (Int64.of_int arity); argv; pending;
                          Int (Int64.of_int max_arity)];
      })) in
      let count = emit_load b "apply_arity" Loadl Long pending in
      let done_ = fresh_label b "apply_done" in
      let dispatch = fresh_label b "apply_dispatch" in
      close_block b (Br (count, dispatch, done_));
      start_block b done_;
      close_block b (Ret (Some result));
      start_block b dispatch;
      let load index =
        let address = ptr_offset b pending (8 * index) "pending_slot" in
        emit_load b "pending_arg" Loadl Long address
      in
      let closure = load 1 in
      for n = 1 to max_arity do
        let jump = fresh_label b "apply_jump" in
        let next = fresh_label b "apply_next" in
        let matches =
          emit_cmp b "apply_matches" Eq Long count (Int (Int64.of_int n)) in
        close_block b (Br (matches, jump, next));
        start_block b jump;
        emit_closure_jump b closure (List.init n (fun index -> load (2 + index)));
        start_block b next
      done;
      close_block b Hlt;
      add_function b { name; export = false; retty = Some Long;
                       params = List.map (fun name -> Long, name) (clos :: params);
                       blocks = finish_blocks b }))

let closure b ~tail clos args =
  let arity = List.length args in
  if not (tail && arity > 0 && fits_tailcall b (arity + 1)
          && try_handler b = None) then
    call_closure b clos args
  else begin
    let header = fresh_label b "apply_header" in
    let check_arity = fresh_label b "apply_arity" in
    let exact = fresh_label b "apply_exact" in
    let slow = fresh_label b "apply_slow" in
    let lo = emit_binop b "clos_tag_bit" And Long clos (Int 1L) in
    let tagged = emit_cmp b "clos_is_int" Ne Long lo (Int 0L) in
    let null = emit_cmp b "clos_is_null" Eq Long clos (Int 0L) in
    let invalid = emit_binop b "clos_invalid" Or Word tagged null in
    close_block b (Br (invalid, slow, header));
    start_block b header;
    let tag_addr = ptr_offset b clos (-12) "clos_tag_addr" in
    let tag = emit_load b "clos_tag" Loaduh Word tag_addr in
    let is_closure = emit_cmp b "is_closure" Eq Word tag (Int (Int64.of_int arc_tag_closure)) in
    close_block b (Br (is_closure, check_arity, slow));
    start_block b check_arity;
    let arity_addr = ptr_offset b clos 8 "clos_arity_addr" in
    let expected = emit_load b "clos_arity" Loadl Long arity_addr in
    let matches = emit_cmp b "clos_exact" Eq Long expected (Int (Int64.of_int arity)) in
    close_block b (Br (matches, exact, slow));
    start_block b exact;
    emit_closure_jump b clos args;
    start_block b slow;
    let helper = tail_apply_entry b arity in
    close_block b (Tail_call { fn = Global helper; args = long_args (clos :: args) });
    unit_const
  end
