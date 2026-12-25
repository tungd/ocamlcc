(* Codegen builder, per-function state, value-tagging helpers, and static
   data emission.

   Value representation (design doc §4.2): the least-significant bit tags
   immediates — [val land 1 = 1] is an unboxed 63-bit integer (OCaml [int],
   bool, char, constant constructor); even words are pointers to heap or
   immortal static objects prefixed by a 16-byte [ArcHeader]. *)

open Qbe_il

(* Group members share a QBE function. External entries use [tag] and
   [group_arity] for dispatch. [has_closure] adds a hidden [ArcClosure*]. *)
type fn_info = {
  global : string;
  arity : int;
  tag : int64 option;
  group_arity : int;
  group_name : string option;
  has_closure : bool;
}

(* A static catch handler (pattern-match lowering): raise sites record their
   predecessor block and argument values for the handler's phis. *)
type handler = {
  hlabel : string;
  mutable hpreds : (string * t list) list; (* reversed *)
}

type tail_entry = {
  target : string;
  mutable predecessors : (string * Qbe_il.t list) list;
}

let tail_entry target = { target; predecessors = [] }
let tail_entry_label entry = entry.target

(* Per-function emission state, swapped atomically by [with_fn_state] when
   lowering nested functions or trampoline groups. *)
type fn_state = {
  mutable open_label : string;
  mutable insts : inst list;   (* reversed *)
  mutable start_allocs : inst list; (* reversed, hoisted to @start *)
  mutable shadow_batch : (Qbe_il.t * int) option;
  mutable term : term option;
  mutable blocks : block list; (* reversed, closed blocks *)
  handlers : (int, handler) Hashtbl.t;
  known_heap : (string, unit) Hashtbl.t;
  mutable known_heap_slots : Ident.Set.t;
  untagged_indices : (Ident.t, Qbe_il.t) Hashtbl.t;
  entry : tail_entry;
  incoming_arity : int;
  self : Ident.t option;
  group_entries : tail_entry Ident.Map.t;
  tagged_entries : (int * (int64 * tail_entry) list) option;
  mutable poll_tick : Qbe_il.t option;
  mutable try_stack : string list;
  mutable compact_arc : bool;
  mutable last_loc : (int * int) option;
  return_ty : Qbe_il.ty;
  in_init : bool;
}

type t = {
  prefix : string;
  target : Target.t;
  may_suspend : Ident.t -> bool;
  optimize : bool;
  locs : Debuginfo.Scoped_location.t Ident.Map.t;
  mutable temp_counter : int;
  mutable label_counter : int;
  mutable data_counter : int;
  vars : (Ident.t, Qbe_il.t) Hashtbl.t;
  mut_vars : (Ident.t, Qbe_il.t) Hashtbl.t;
  loans : (Ident.t, Qbe_il.t) Hashtbl.t;
  funs : (Ident.t, fn_info) Hashtbl.t;
  emitted_funs : (Ident.t, string * bool * int) Hashtbl.t;
  clos_wrappers : (Ident.t, string) Hashtbl.t;
  tail_apply_helpers : (int, string) Hashtbl.t;
  groups : (string, (Ident.t * Anf.lfunction) list) Hashtbl.t;
  compiled_groups : (string, unit) Hashtbl.t;
  mutable group_counter : int;
  float_consts : (int64, string) Hashtbl.t;
  used_globals : (string, unit) Hashtbl.t;
  mutable funcs : func list; (* reversed *)
  mutable datas : data list; (* reversed *)
  mutable cur_fn : fn_state;
}

let fresh_fn_state ?(entry_label = "start") ?(self = None)
    ?(group_entries = Ident.Map.empty) ?tagged_entries
    ?(return_ty = Long) ?(in_init = false) ~incoming_arity () =
  { open_label = "start";
    insts = [];
    start_allocs = [];
    shadow_batch = None;
    term = None;
    blocks = [];
    handlers = Hashtbl.create 8;
    known_heap = Hashtbl.create 16;
    known_heap_slots = Ident.Set.empty;
    untagged_indices = Hashtbl.create 4;
    entry = tail_entry entry_label;
    incoming_arity;
    self;
    group_entries;
    tagged_entries;
    poll_tick = None;
    try_stack = [];
    compact_arc = false;
    last_loc = None;
    return_ty;
    in_init }

let create ?(target = Target.detect_host_target ()) ?(may_suspend = fun _ -> true)
    ?(optimize = true) ?(locs = Ident.Map.empty) prefix =
  { prefix;
    target;
    may_suspend;
    optimize;
    locs;
    temp_counter = 0;
    label_counter = 0;
    data_counter = 0;
    vars = Hashtbl.create 16;
    mut_vars = Hashtbl.create 8;
    loans = Hashtbl.create 8;
    funs = Hashtbl.create 16;
    emitted_funs = Hashtbl.create 16;
    clos_wrappers = Hashtbl.create 16;
    tail_apply_helpers = Hashtbl.create 4;
    groups = Hashtbl.create 8;
    compiled_groups = Hashtbl.create 8;
    group_counter = 0;
    float_consts = Hashtbl.create 16;
    used_globals = Hashtbl.create 16;
    funcs = [];
    datas = [];
    cur_fn = fresh_fn_state ~in_init:true ~incoming_arity:0 () }

(* Execute [f ()] with an isolated [fn_state], restoring the enclosing
   function's state even if [f] raises. *)
let with_fn_state ?group_entries ?tagged_entries ?return_ty b ~self ~entry_label ~in_init ~incoming_arity f =
  let saved = b.cur_fn in
  b.cur_fn <- fresh_fn_state ~entry_label ~self ?group_entries ?tagged_entries ?return_ty ~in_init ~incoming_arity ();
  Fun.protect ~finally:(fun () -> b.cur_fn <- saved) f

(* Temporarily shadow [b.vars] entries for [bindings] and restore prior
   values (or remove new ones) on exit. *)
let with_shadowed_vars b ids f =
  let saved = List.map (fun vid -> (vid, Hashtbl.find_opt b.vars vid)) ids in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun (vid, prev) ->
          match prev with
          | Some v -> Hashtbl.replace b.vars vid v
          | None -> Hashtbl.remove b.vars vid)
        saved)
    f

let bind_value b id value = Hashtbl.replace b.vars id value
let bound_value b id = Hashtbl.find b.vars id
let bound_value_opt b id = Hashtbl.find_opt b.vars id
let forget_value b id = Hashtbl.remove b.vars id

let with_value b id value f =
  bind_value b id value;
  let result = f () in
  forget_value b id;
  result

(* The reference that a loan holds if there are several threads, or unit. *)
let loan_reference b id = Hashtbl.find_opt b.loans id
let with_loan b id reference f =
  Hashtbl.replace b.loans id reference;
  let result = f () in
  Hashtbl.remove b.loans id;
  result

let bind_slot b id slot = Hashtbl.replace b.mut_vars id slot
let mutable_slot b id = Hashtbl.find b.mut_vars id
let mutable_slot_opt b id = Hashtbl.find_opt b.mut_vars id
let forget_slot b id = Hashtbl.remove b.mut_vars id

let function_info b id = Hashtbl.find b.funs id
let function_info_opt b id = Hashtbl.find_opt b.funs id
let declare_function b id info = Hashtbl.replace b.funs id info
let forget_function b id = Hashtbl.remove b.funs id
let record_function b id info = Hashtbl.replace b.emitted_funs id info
let emitted_function b id = Hashtbl.find_opt b.emitted_funs id

let closure_wrapper b = Sys_util.memoized b.clos_wrappers

let fresh_group_name b =
  let name = Printf.sprintf "ocamlcc_%s_group%d" b.prefix b.group_counter in
  b.group_counter <- b.group_counter + 1;
  name

let declare_group b name members = Hashtbl.replace b.groups name members
let with_uncompiled_group b name compile =
  if not (Hashtbl.mem b.compiled_groups name) then begin
    Hashtbl.replace b.compiled_groups name ();
    compile (Hashtbl.find b.groups name)
  end

let next_data_name b base =
  let name = Printf.sprintf "%s.%d" base b.data_counter in
  b.data_counter <- b.data_counter + 1;
  name

let module_prefix b = b.prefix
let add_function b func = b.funcs <- func :: b.funcs
let add_data b data = b.datas <- data :: b.datas

let finish_module b ~initializers =
  { funcs = List.rev_append b.funcs initializers; datas = List.rev b.datas }

let open_label b = b.cur_fn.open_label
let block_is_open b = b.cur_fn.term = None
let may_suspend b id = b.may_suspend id
let optimize b = b.optimize
let compact_arc b = b.cur_fn.compact_arc
let in_initializer b = b.cur_fn.in_init
let return_ty b = b.cur_fn.return_ty
let self b = b.cur_fn.self
let group_entry b id = Ident.Map.find_opt id b.cur_fn.group_entries
let poll_tick b = b.cur_fn.poll_tick
let set_poll_tick b tick = b.cur_fn.poll_tick <- tick

let try_handler b =
  match b.cur_fn.try_stack with
  | label :: _ -> Some label
  | [] -> None
let with_try_handler b label f =
  let frame = b.cur_fn in
  let saved = frame.try_stack in
  frame.try_stack <- label :: saved;
  Fun.protect ~finally:(fun () -> frame.try_stack <- saved) f

let known_heap_slot b id = Ident.Set.mem id b.cur_fn.known_heap_slots
let untagged_index b id = Hashtbl.find_opt b.cur_fn.untagged_indices id
let with_untagged_index b id index f =
  let indices = b.cur_fn.untagged_indices in
  Hashtbl.add indices id index;
  Fun.protect ~finally:(fun () -> Hashtbl.remove indices id) f

(* QBE identifiers allow alphanumerics, '.', '_' and '$'. *)
let sanitize name =
  String.map
    (fun c ->
      if
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '.' || c = '_' || c = '$'
      then c
      else '_')
    name

let alloc_global_name b id =
  let base =
    (* '.' joins are unambiguous: Ident names never contain dots, so unit
       prefix and entry name cannot blur across the boundary (unlike '_',
       where unit Cmarkit_html's block collided with Cmarkit's html_block). *)
    Printf.sprintf "ocamlcc_%s.%s" b.prefix (sanitize (Ident.name id))
  in
  let rec pick n =
    let cand = if n = 0 then base else Printf.sprintf "%s_%d" base n in
    if not (Hashtbl.mem b.used_globals cand) then begin
      Hashtbl.replace b.used_globals cand ();
      cand
    end
    else pick (n + 1)
  in
  pick 0

let declare_local b id ~arity ~has_closure =
  let global = alloc_global_name b id in
  declare_function b id
    { global; arity; tag = None; group_arity = arity; group_name = None; has_closure };
  global

let assign_group b name ids on_entry =
  let members = List.map (fun id -> id, function_info b id) ids in
  let group_arity = List.fold_left (fun arity (_, info) -> max arity info.arity) 0 members in
  List.iteri (fun i (id, previous) ->
    let updated = { previous with global = name; group_arity; group_name = Some name;
                                  tag = Some (Int64.of_int (i + 1)) } in
    declare_function b id updated;
    on_entry previous updated) members

let fresh_name b base =
  let n = Printf.sprintf "%s.%d" base b.temp_counter in
  b.temp_counter <- b.temp_counter + 1;
  n

let fresh_temp b base = Temp (fresh_name b base)

let fresh_label b base =
  let l = Printf.sprintf "%s.%d" base b.label_counter in
  b.label_counter <- b.label_counter + 1;
  l

let is_known_heap b = function
  | Temp name -> Hashtbl.mem b.cur_fn.known_heap name
  | _ -> false

let mark_heap b value =
  (match value with
  | Temp name -> Hashtbl.replace b.cur_fn.known_heap name ()
  | _ -> ());
  value

let with_known_heap b value f =
  match value with
  | Temp name when not (is_known_heap b value) ->
      let facts = b.cur_fn.known_heap in
      Hashtbl.replace facts name ();
      Fun.protect ~finally:(fun () -> Hashtbl.remove facts name) f
  | _ -> f ()

(* A dereference proves the loaded value, and further loads from
   the same stack slot until a store or control-flow merge. *)
let forget_heap_slot b slot =
  b.cur_fn.known_heap_slots <- Ident.Set.remove slot b.cur_fn.known_heap_slots

let forget_heap_slots b =
  b.cur_fn.known_heap_slots <- Ident.Set.empty

let with_heap_slot b slot f =
  if Ident.Set.mem slot b.cur_fn.known_heap_slots then f ()
  else begin
    b.cur_fn.known_heap_slots <- Ident.Set.add slot b.cur_fn.known_heap_slots;
    Fun.protect ~finally:(fun () -> forget_heap_slot b slot) f
  end

let emit b inst =
  if b.cur_fn.term <> None then invalid_arg "codegen: instruction after terminator";
  (match inst with
  | Copy (Long, dst, source) when is_known_heap b source -> ignore (mark_heap b dst)
  | Phi (Long, dst, (_ :: _ as incoming))
    when List.for_all (fun (_, value) -> is_known_heap b value) incoming ->
      ignore (mark_heap b dst)
  | _ -> ());
  b.cur_fn.insts <- inst :: b.cur_fn.insts

let define_temp b hint make =
  let dst = fresh_temp b hint in
  emit b (make dst);
  dst

let emit_binop b hint op ty lhs rhs = define_temp b hint (fun dst -> Binop (op, ty, dst, lhs, rhs))
let emit_cmp b hint op ty lhs rhs = define_temp b hint (fun dst -> Cmp (op, ty, dst, lhs, rhs))
let emit_load b hint op ty address = define_temp b hint (fun dst -> Load (op, ty, dst, address))
let emit_call b hint ty call = define_temp b hint (fun dst -> Call (ty, dst, call))
let emit_phi b hint ty incoming = define_temp b hint (fun dst -> Phi (ty, dst, incoming))

let emit_loc b id =
  if not (Ident.Map.is_empty b.locs) && b.cur_fn.term = None then
    match Ident.Map.find_opt id b.locs with
    | Some (Debuginfo.Scoped_location.Loc_known { loc; _ }) ->
        let start = loc.Location.loc_start in
        let line = start.pos_lnum and col = max 0 (start.pos_cnum - start.pos_bol) in
        if b.cur_fn.last_loc <> Some (line, col) then begin
          b.cur_fn.last_loc <- Some (line, col);
          emit b (Dbgloc (line, col))
        end
    | _ -> ()

(* Hoist fixed-size alloc8 slots to @start so QBE treats them as static frame
   slots rather than dynamic alloca inside loops or tail-recursive @loop. *)
let emit_start_alloc b dst bytes =
  b.cur_fn.start_allocs <-
    Alloc8 (dst, Int (Int64.of_int bytes)) :: b.cur_fn.start_allocs

let shadow_batch_slot b words =
  let slot, capacity = match b.cur_fn.shadow_batch with
    | Some batch -> batch
    | None -> fresh_temp b "shadow_args", 0
  in
  b.cur_fn.shadow_batch <- Some (slot, max words capacity);
  slot

let finish_blocks b =
  let allocs = List.rev b.cur_fn.start_allocs in
  let allocs = match b.cur_fn.shadow_batch with
    | None -> allocs
    | Some (slot, words) -> Alloc8 (slot, Int (Int64.of_int (8 * words))) :: allocs
  in
  let blocks = List.rev b.cur_fn.blocks in
  let blocks =
    if allocs = [] then blocks
    else
      List.map
        (fun blk ->
          if String.equal blk.label "start" then
            { blk with insts = allocs @ blk.insts }
          else blk)
        blocks
  in
  let names : Qbe_il.Names.t =
    { temp_counter = b.temp_counter; label_counter = b.label_counter }
  in
  let blocks, names = Qbe_il.optimize_blocks ~optimize:b.optimize names blocks in
  b.temp_counter <- names.temp_counter;
  b.label_counter <- names.label_counter;
  blocks

let close_block b term =
  match b.cur_fn.term with
  | Some _ -> invalid_arg "codegen: block already terminated"
  | None ->
      b.cur_fn.blocks <-
        { label = b.cur_fn.open_label; insts = List.rev b.cur_fn.insts; term }
        :: b.cur_fn.blocks;
      b.cur_fn.insts <- [];
      b.cur_fn.term <- Some term

let add_entry_predecessor b entry values =
  entry.predecessors <- (open_label b, values) :: entry.predecessors

let jump_to_tail_entry b entry values =
  add_entry_predecessor b entry values;
  close_block b (Jmp entry.target)

let jump_to_entry b values =
  let entry =
    Option.bind b.cur_fn.tagged_entries (fun (index, arms) ->
      match List.nth_opt values index with
      | Some (Int tag) -> List.assoc_opt tag arms
      | _ -> None)
    |> Option.value ~default:b.cur_fn.entry
  in
  jump_to_tail_entry b entry values

let insert_entry_phis b entry binder_names =
  if binder_names <> [] then begin
    let sites = List.rev entry.predecessors in
    let phis =
      List.mapi
        (fun i (ty, name) ->
          let args = List.map (fun (lbl, vs) -> lbl, List.nth vs i) sites in
          Phi (ty, Temp name, args))
        binder_names
    in
    b.cur_fn.blocks <-
      List.map
        (fun blk ->
          if blk.label = entry.target then { blk with insts = phis @ blk.insts }
          else blk)
        b.cur_fn.blocks
  end

let insert_header_phis b binder_names start_values =
  let entry = b.cur_fn.entry in
  entry.predecessors <- entry.predecessors @ [ "start", start_values ];
  insert_entry_phis b entry binder_names

let with_static_handler b id label f =
  let handlers = b.cur_fn.handlers in
  let previous = Hashtbl.find_opt handlers id in
  let handler = { hlabel = label; hpreds = [] } in
  Hashtbl.replace handlers id handler;
  Fun.protect
    ~finally:(fun () ->
      match previous with
      | Some outer -> Hashtbl.replace handlers id outer
      | None -> Hashtbl.remove handlers id)
    (fun () ->
      let value = f () in
      value, List.rev handler.hpreds)

let jump_static_handler b id values =
  match Hashtbl.find_opt b.cur_fn.handlers id with
  | Some handler ->
      let vs = values () in
      handler.hpreds <- (b.cur_fn.open_label, vs) :: handler.hpreds;
      close_block b (Jmp handler.hlabel)
  | None -> failwith "codegen: uncaught static raise"

let start_block b label =
  (match b.cur_fn.term with
  | None -> if b.cur_fn.insts <> [] then close_block b (Jmp label)
  | Some _ -> ());
  b.cur_fn.open_label <- label;
  b.cur_fn.term <- None;
  b.cur_fn.last_loc <- None

let close_ret b value =
  match b.cur_fn.term with
  | Some _ -> ()
  | None -> close_block b (Ret value)

(* ------------------------------------------------------------------ *)
(* Value representation & static data helpers                          *)
(* ------------------------------------------------------------------ *)

let arc_tag_array = 245
let arc_tag_closure = 247
let arc_tag_string = 252
let arc_tag_float = 253
let arc_tag_float_array = 254
let arc_tag_custom = 255

let custom_kind_int32 = 0l
let custom_kind_int64 = 1l
let custom_kind_nativeint = 2l

let unit_const = Int 1L

let max_tailcall_args b = Target.max_tailcall_args b.target ~incoming_arity:b.cur_fn.incoming_arity

let fits_tailcall b ?(incoming_arity = b.cur_fn.incoming_arity) argc =
  argc <= Target.max_tailcall_args b.target ~incoming_arity

let tail_apply_helper b arity emit =
  Sys_util.memoized b.tail_apply_helpers arity (fun () ->
    let name = Printf.sprintf "ocamlcc_tail_apply_%s_%d" b.prefix arity in
    emit name;
    name)

let return_call b ~tail call =
  if tail && try_handler b = None && fits_tailcall b (List.length call.args) then begin
    close_block b (Tail_call call);
    unit_const
  end else begin
    let dst = fresh_temp b "call" in
    emit b (Call (Long, dst, call));
    dst
  end

let tag_int n = Int64.logor (Int64.mul (Int64.of_int n) 2L) 1L

let ptr_offset b base off_bytes base_name =
  if off_bytes = 0 then base
  else
    define_temp b base_name (fun dst -> Binop (Add, Long, dst, base, Int (Int64.of_int off_bytes)))

let untag b = function
  | Int value -> Int (Int64.shift_right value 1)
  | value ->
      emit_binop b "untag" Sar Long value (Int 1L)

let retag b v =
  let t = emit_binop b "retag" Shl Long v (Int 1L) in
  emit_binop b "tag" Add Long t (Int 1L)

let find_ocaml_value b id =
  match Hashtbl.find_opt b.vars id with
  | Some _ as value -> value
  | None -> Option.map (retag b) (Hashtbl.find_opt b.cur_fn.untagged_indices id)

let reserve_data_name b prefix =
  let name = Printf.sprintf "%s.%d" prefix b.data_counter in
  b.data_counter <- b.data_counter + 1;
  name

let add_immortal_data b name ~tag ~scan ~byte_size ~reserved fields =
  let header = [D_word (-1l); D_half tag; D_half scan; D_word byte_size; D_word reserved] in
  add_data b { name; export = false; align = Some 16; items = header @ fields };
  name

(* Emits an immortal ArcHeader + NUL-terminated bytes for a string literal
   and returns the data symbol (payload starts at offset 16). *)
let string_data b s =
  let name = reserve_data_name b "str" in
  let len = String.length s in
  let plain c =
    let c = Char.code c in
    c >= 0x20 && c <= 0x7e && c <> Char.code '"' && c <> Char.code '\\'
  in
  let byte_items =
    let rec go run acc i =
      if i >= len then
        List.rev (D_byte 0 :: (if run = "" then acc else D_str run :: acc))
      else if plain s.[i] then
        go (String.concat "" [ run; String.make 1 s.[i] ]) acc (i + 1)
      else
        go ""
          (D_byte (Char.code s.[i]) :: (if run = "" then acc else D_str run :: acc))
          (i + 1)
    in
    go "" [] 0
  in
  add_immortal_data b name ~tag:arc_tag_string ~scan:0
    ~byte_size:(Int32.of_int (len + 1)) ~reserved:(Int32.of_int len) byte_items

let immortal_box_data b ~prefix ~tag ~byte_size ?(reserved = 0l) items =
  let name = reserve_data_name b prefix in
  add_immortal_data b name ~tag ~scan:0 ~byte_size ~reserved items

let float_data b f =
  let bits = Int64.bits_of_float f in
  Sys_util.memoized b.float_consts bits (fun () ->
    immortal_box_data b ~prefix:"flt" ~tag:arc_tag_float ~byte_size:8l
      [ D_long bits ])

let custom_data b kind bits =
  immortal_box_data b ~prefix:"cst" ~tag:arc_tag_custom ~byte_size:8l
    ~reserved:kind [ D_long bits ]

let float_array_data b fs =
  let items = List.map (fun f -> D_long (Int64.bits_of_float f)) fs in
  immortal_box_data b ~prefix:"fa" ~tag:arc_tag_float_array
    ~byte_size:(Int32.of_int (8 * List.length fs)) items

let static_payload_ptr b hint symbol =
  mark_heap b (emit_binop b hint Add Long (Global symbol) (Int 16L))

type constant_placement = Immediate of int64 | Static of string * string

let rec place_constant b : Anf.const_item -> constant_placement = function
  | C_int n -> Immediate (tag_int n)
  | C_char ch -> Immediate (tag_int (Char.code ch))
  | C_string s -> Static ("str", string_data b s)
  | C_float f -> Static ("flt", float_data b f)
  | C_int32 n -> Static ("i32", custom_data b custom_kind_int32 (Int64.of_int32 n))
  | C_int64 n -> Static ("i64", custom_data b custom_kind_int64 n)
  | C_nativeint n -> Static ("nat", custom_data b custom_kind_nativeint (Int64.of_nativeint n))
  | C_float_array fs -> Static ("farr", float_array_data b fs)
  | C_block (tag, items) -> Static ("cblk", emit_const_block b tag items)

and emit_const_block b tag items =
  let name = reserve_data_name b "cblk" in
  let scan = List.length items in
  let fields = List.map (fun item ->
    match place_constant b item with
    | Immediate n -> D_long n
    | Static (_, symbol) -> D_ref (symbol, 16L)) items in
  add_immortal_data b name ~tag ~scan
    ~byte_size:(Int32.of_int (8 * scan)) ~reserved:0l fields

let emit_constant b constant =
  match place_constant b constant with
  | Immediate n -> Int n
  | Static (hint, symbol) -> static_payload_ptr b hint symbol

(* ------------------------------------------------------------------ *)
(* Shared runtime/lowering helpers                                     *)
(* ------------------------------------------------------------------ *)

(* The immutable descriptor has the layout of Printexc.Known_location.
   Keep its source scope intact even when lowering to a shared SCC entry. *)
let trace_site b ~is_raise id =
  match Ident.Map.find_opt id b.locs with
  | None | Some Debuginfo.Scoped_location.Loc_unknown -> None
  | Some (Loc_known { loc; scopes }) ->
      let first = loc.Location.loc_start and last = loc.loc_end in
      let name = Debuginfo.Scoped_location.string_of_scopes scopes in
      let name = if name <> "" then name else
        match self b with None -> b.prefix | Some id -> b.prefix ^ "." ^ Ident.name id in
      Some (emit_constant b (C_block (0, [
        C_int (Bool.to_int is_raise); C_string first.pos_fname;
        C_int first.pos_lnum; C_int (first.pos_cnum - first.pos_bol);
        C_int (last.pos_cnum - first.pos_bol);
        C_int last.pos_lnum; C_int (last.pos_cnum - last.pos_bol);
        C_int 0; C_string name])))

let pad_to n (vs : Qbe_il.t list) : Qbe_il.t list =
  vs @ List.init (max 0 (n - List.length vs)) (fun _ -> unit_const)

let split_at n xs =
  let rec go acc i = function
    | rest when i <= 0 -> (List.rev acc, rest)
    | [] -> (List.rev acc, [])
    | x :: rest -> go (x :: acc) (i - 1) rest
  in
  go [] n xs

let cmp_of_ocaml : Lambda.integer_comparison -> Cmp.t = function
  | Ceq -> Eq
  | Cne -> Ne
  | Clt -> Slt
  | Cle -> Sle
  | Cgt -> Sgt
  | Cge -> Sge

(* Header offsets are relative to the [ArcHeader] base: its 32-bit count,
   16-bit tag, and collector flags at byte 12. Keep the collector's first
   candidate registration and all destruction in the runtime. *)
let emit_atomic_rc b operation value done_ =
  let header = ptr_offset b value (-16) "rc_header" in
  let count = fresh_temp b "rc_count" in
  let immortal = fresh_temp b "rc_immortal" in
  let mortal = fresh_label b "rc_mortal" in
  emit b (Load (Loadw, Word, count, header));
  emit b (Cmp (Eq, Word, immortal, count, Int (-1L)));
  close_block b (Br (immortal, done_, mortal));
  start_block b mortal;
  match operation with
  | `Retain ->
      emit b (Atincw header);
      close_block b (Jmp done_)
  | `Release ->
      let shared = fresh_label b "rc_shared" in
      let decrement = fresh_label b "rc_decrement" in
      let dead = fresh_label b "rc_release_slow" in
      let slow = fresh_label b "rc_release_slow" in
      let has_other_owner = emit_cmp b "rc_shared" Ult Word (Int 1L) count in
      close_block b (Br (has_other_owner, shared, slow));
      start_block b shared;
      let flags_addr = ptr_offset b header 12 "rc_flags_ptr" in
      let flags = fresh_temp b "rc_flags" in
      let buffered = fresh_temp b "rc_buffered" in
      emit b (Load (Loadw, Word, flags, flags_addr));
      emit b (Binop (And, Word, buffered, flags, Int 4L));
      let tag = fresh_temp b "rc_object_tag" in
      let tag_addr = ptr_offset b header 4 "rc_tag_ptr" in
      emit b (Load (Loaduh, Word, tag, tag_addr));
      let leaf_index = fresh_temp b "rc_leaf_index" in
      let leaf = fresh_temp b "rc_leaf" in
      emit b (Binop (Sub, Word, leaf_index, tag, Int (Int64.of_int arc_tag_string)));
      emit b (Cmp (Ult, Word, leaf, leaf_index,
                  Int (Int64.of_int (arc_tag_custom - arc_tag_string + 1))));
      let can_decrement = emit_binop b "rc_can_decrement" Or Word buffered leaf in
      close_block b (Br (can_decrement, decrement, slow));
      start_block b decrement;
      let is_last = fresh_temp b "rc_last" in
      emit b (Atdecw (is_last, header));
      close_block b (Br (is_last, dead, done_));
      start_block b dead;
      emit b (Call_void { fn = Global "ocamlcc_release_dead"; args = [ (Long, value) ] });
      close_block b (Jmp done_);
      start_block b slow;
      emit b (Call_void { fn = Global "arc_release"; args = [ (Long, value) ] });
      close_block b (Jmp done_)

let with_compact_arc b f =
  let state = b.cur_fn in
  let saved = state.compact_arc in
  state.compact_arc <- true;
  Fun.protect ~finally:(fun () -> state.compact_arc <- saved) f

let branch_unless_heap b value done_ =
  (* Isolate the low bit. Zero and tagged immediates give 0 and 1;
     an aligned non-null pointer gives an unsigned value above 1. *)
  let neg = fresh_temp b "rc_neg" in
  let lowbit = fresh_temp b "rc_lowbit" in
  let is_heap = fresh_temp b "rc_is_heap" in
  let heap = fresh_label b "rc_heap" in
  emit b (Neg (Long, neg, value));
  emit b (Binop (And, Long, lowbit, value, neg));
  emit b (Cmp (Ult, Long, is_heap, Int 1L, lowbit));
  close_block b (Br (is_heap, heap, done_));
  start_block b heap

let emit_arc_if_heap b operation value =
  let call ~tagged =
    let fn =
      match operation with `Retain -> "arc_retain" | `Release -> "arc_release"
    in
    let fn = if tagged then fn ^ "_val" else fn in
    emit b (Call_void { fn = Global fn; args = [ (Long, value) ] })
  in
  match value with
  | Int n when n = 0L || Int64.logand n 1L = 1L -> ()
  | _ ->
      let guarded = not (is_known_heap b value) in
      if b.cur_fn.compact_arc then
        call ~tagged:guarded
      else begin
        let done_ = fresh_label b "rc_done" in
        if guarded then branch_unless_heap b value done_;
        emit_atomic_rc b operation value done_;
        start_block b done_
      end

(* Only one thread can change a mutable field while this is zero. Afterwards
   a field and the count of its value must change as one step, because
   another thread can release the value between the load and the retain.
   An aligned load is a relaxed atomic read on the supported targets. *)
let branch_if_threads b ~shared ~local =
  let threads = fresh_temp b "threads" in
  emit b (Load (Loadw, Word, threads, Global "ocamlcc_threads_started"));
  close_block b (Br (threads, shared, local))

let load_shared b addr =
  emit_call b "shared" Long { fn = Global "ocamlcc_load_shared"; args = [Long, addr] }

let load_mutable b addr =
  if b.cur_fn.compact_arc then load_shared b addr
  else begin
    let value = emit_load b "mfld" Loadl Long addr in
    let heap_end = fresh_label b "mfld_done" in
    let start = b.cur_fn.open_label in
    branch_unless_heap b value heap_end;
    let shared = fresh_label b "arc_shared" and local = fresh_label b "mfld_local" in
    branch_if_threads b ~shared ~local;
    start_block b shared;
    let current = load_shared b addr in
    close_block b (Jmp heap_end);
    start_block b local;
    let retained = fresh_label b "rc_done" in
    emit_atomic_rc b `Retain value retained;
    start_block b retained;
    close_block b (Jmp heap_end);
    start_block b heap_end;
    emit_phi b "mval" Long [ (start, value); (shared, current); (retained, value) ]
  end

(* The loaded value, and what to release after the last read. *)
let load_loan b addr =
  let shared = fresh_label b "arc_shared" and local = fresh_label b "loan_local" in
  let done_ = fresh_label b "loan_done" in
  branch_if_threads b ~shared ~local;
  start_block b shared;
  let current = load_shared b addr in
  close_block b (Jmp done_);
  start_block b local;
  let value = emit_load b "mfld" Loadl Long addr in
  close_block b (Jmp done_);
  start_block b done_;
  let result = emit_phi b "loan" Long [ (shared, current); (local, value) ] in
  result, emit_phi b "loan_ref" Long [ (shared, current); (local, unit_const) ]

let release_loan b reference =
  let release = fresh_label b "arc_shared" and done_ = fresh_label b "loan_released" in
  let held = emit_cmp b "loan_held" Ne Long reference unit_const in
  close_block b (Br (held, release, done_));
  start_block b release;
  emit b (Call_void { fn = Global "arc_release_val"; args = [Long, reference] });
  close_block b (Jmp done_);
  start_block b done_

(* Takes the reference in [value]. *)
let store_mutable b addr value =
  let shared = fresh_label b "arc_shared" and local = fresh_label b "mset_local" in
  let done_ = fresh_label b "mset_done" in
  branch_if_threads b ~shared ~local;
  start_block b shared;
  emit b (Call_void { fn = Global "ocamlcc_store_shared"; args = [Long, addr; Long, value] });
  close_block b (Jmp done_);
  start_block b local;
  let old = emit_load b "oldf" Loadl Long addr in
  emit b (Store (Storel, value, addr));
  emit_arc_if_heap b `Release old;
  close_block b (Jmp done_);
  start_block b done_

let finish_bounds_guard b ?drop_on_oob ?on_oob ~result_type prefix lok loob on_ok =
  let raise_oob () =
    start_block b loob;
    with_compact_arc b (fun () -> Option.iter (emit_arc_if_heap b `Release) drop_on_oob);
    emit b (Call_void { fn = Global "ocamlcc_raise_invalid_arg_oob"; args = [] })
  in
  match on_oob with
  | Some unwind ->
      raise_oob ();
      unwind ();
      start_block b lok;
      on_ok ()
  | None ->
      let ldone = fresh_label b (prefix ^ "_done") in
      start_block b lok;
      let ok_res = on_ok () in
      let lok_end = b.cur_fn.open_label in
      close_block b (Jmp ldone);
      raise_oob ();
      let failure =
        if result_type = Double then begin
          let zero = fresh_temp b "bnd_zero" in
          emit b (Cast (Double, zero, Int 0L));
          zero
        end else unit_const
      in
      let loob_end = b.cur_fn.open_label in
      close_block b (Jmp ldone);
      start_block b ldone;
      emit_phi b (prefix ^ "v") result_type [ (lok_end, ok_res); (loob_end, failure) ]

let compile_bounds_guarded b ?drop_on_oob ?on_oob ?(result_type = Long)
    idx_untagged len_val on_ok =
  let ok = emit_cmp b "bnd" Ult Long idx_untagged len_val in
  let lok = fresh_label b "bnd_ok" in
  let loob = fresh_label b "bnd_oob" in
  close_block b (Br (ok, lok, loob));
  finish_bounds_guard b ?drop_on_oob ?on_oob ~result_type "bnd" lok loob on_ok

let compile_bytes_slice_bounds_guarded b ?on_oob ?(result_type = Long)
    idx_untagged len_val width on_ok =
  if width <= 1 then
    compile_bounds_guarded b ?on_oob ~result_type idx_untagged len_val on_ok
  else
    let has_room =
      define_temp b "sroom" (fun dst -> Cmp (Sge, Long, dst, len_val, Int (Int64.of_int width))) in
    let lroom = fresh_label b "sroom_ok" in
    let lok = fresh_label b "sbnd_ok" in
    let loob = fresh_label b "sbnd_oob" in
    close_block b (Br (has_room, lroom, loob));
    start_block b lroom;
    let limit =
      define_temp b "slim" (fun dst -> Binop (Sub, Long, dst, len_val, Int (Int64.of_int (width - 1)))) in
    let ok = emit_cmp b "sbnd" Ult Long idx_untagged limit in
    close_block b (Br (ok, lok, loob));
    finish_bounds_guard b ?on_oob ~result_type "sbnd" lok loob on_ok

let string_len_raw b sv =
  let addr = emit_binop b "slenp" Sub Long sv (Int 4L) in
  emit_load b "slen" Loaduw Long addr

let array_len_raw b av =
  let addr = emit_binop b "alenp" Sub Long av (Int 8L) in
  let bsz = emit_load b "absz" Loaduw Long addr in
  emit_binop b "alen" Shr Long bsz (Int 3L)

let allocate_block b ?reuse hint ~tag ~scan ~bytes =
  let layout =
    [Long, Int (Int64.of_int tag); Long, Int (Int64.of_int scan); Long, Int (Int64.of_int bytes)]
  in
  let symbol, args =
    match reuse with
    | Some (primary, Some fallback) -> "arc_alloc_reuse_or", (Long, primary) :: (Long, fallback) :: layout
    | Some (primary, None) -> "arc_alloc_reuse", (Long, primary) :: layout
    | None -> "arc_alloc", layout
  in
  emit_call b hint Long { fn = Global symbol; args }

let emit_block_alloc b ?reuse (scan : Anf.block_scan) (tag : int) (vs : Qbe_il.t list) : Qbe_il.t =
  match vs with
  | [] -> unit_const
  | [first; second] when tag = 0 && scan <> Scan_none && Option.is_none reuse ->
      let obj = emit_call b "blk" Long
        { fn = Global "arc_alloc_pair"; args = [Long, first; Long, second] } in
      mark_heap b obj
  | _ ->
      let n = List.length vs in
      let scan_count = if scan = Anf.Scan_none then 0 else n in
      let obj = allocate_block b ?reuse "blk" ~tag ~scan:scan_count ~bytes:(8 * n) in
      List.iteri
        (fun i v ->
          let addr = ptr_offset b obj (8 * i) "fldp" in
          emit b (Store (Storel, v, addr)))
        vs;
      mark_heap b obj
