(* QBE IL rendering and local block optimizations. *)

include Qbe_types

let string_of_load_op = function
  | Loadl -> "loadl"
  | Loadw -> "loadw"
  | Loaduh -> "loaduh"
  | Loadub -> "loadub"
  | Loadsw -> "loadsw"
  | Loaduw -> "loaduw"
  | Loadd -> "loadd"

let string_of_store_op = function
  | Storel -> "storel"
  | Storew -> "storew"
  | Storeh -> "storeh"
  | Storeb -> "storeb"
  | Stored -> "stored"

let float_opcode = function
  | Fcmp.Feq -> "ceqd"
  | Fne -> "cned"
  | Flt -> "cltd"
  | Fle -> "cled"
  | Fgt -> "cgtd"
  | Fge -> "cged"
  | Fuo -> "cuod"
  | Fo -> "cod"

let string_of_t ~is_local ~pic ~name = function
  | Temp s -> "%" ^ s
  | Global s ->
      if pic && not (is_local s) then "extern $" ^ name s else "$" ^ name s
  | Extern s -> if pic then "extern $" ^ name s else "$" ^ name s
  | Int n -> Int64.to_string n

let string_of_ty = function
  | Word -> "w"
  | Long -> "l"
  | Double -> "d"

let string_of_args st args =
  args
  |> List.map (fun (ty, v) ->
         string_of_ty ty ^ " " ^ st v)
  |> String.concat ", "

(* Binders (block/function parameters) are named, unlike call arguments. *)
let string_of_binders binders =
  binders
  |> List.map (fun (ty, n) -> string_of_ty ty ^ " %" ^ n)
  |> String.concat ", "

let string_of_inst st inst =
  let unary ty dst op src =
    Printf.sprintf "%s =%s %s %s" (st dst) (string_of_ty ty) op (st src) in
  let binary ty dst op a b =
    Printf.sprintf "%s =%s %s %s, %s" (st dst) (string_of_ty ty) op (st a) (st b) in
  match inst with
  | Binop (op, ty, dst, a, b) -> binary ty dst (Binop.to_string op) a b
  | Neg (ty, dst, a) -> unary ty dst "neg" a
  | Cmp (c, ty, dst, a, b) -> binary ty dst ("c" ^ Cmp.to_string c ^ string_of_ty ty) a b
  | Fcmp (c, ty, dst, a, b) -> binary ty dst (float_opcode c) a b
  | Cast (ty, dst, a) -> unary ty dst "cast" a
  | Extsw (dst, a) -> unary Long dst "extsw" a
  | Sltof (ty, dst, a) -> unary ty dst "sltof" a
  | Dtosi (ty, dst, a) -> unary ty dst "dtosi" a
  | Phi (ty, dst, args) ->
      Printf.sprintf "%s =%s phi %s" (st dst) (string_of_ty ty)
        (args |> List.map (fun (lbl, v) -> "@" ^ lbl ^ " " ^ st v) |> String.concat ", ")
  | Copy (ty, dst, src) -> unary ty dst "copy" src
  | Load (op, ty, dst, addr) -> unary ty dst (string_of_load_op op) addr
  | Store (op, v, addr) ->
      Printf.sprintf "%s %s, %s" (string_of_store_op op) (st v) (st addr)
  | Atincw addr -> Printf.sprintf "atincw %s" (st addr)
  | Atdecw (dst, addr) -> unary Word dst "atdecw" addr
  | Alloc8 (dst, sz) -> unary Long dst "alloc8" sz
  | Call (ty, dst, { fn; args }) ->
      Printf.sprintf "%s =%s call %s(%s)" (st dst) (string_of_ty ty) (st fn)
        (string_of_args st args)
  | Call_void { fn; args } ->
      Printf.sprintf "call %s(%s)" (st fn) (string_of_args st args)
  | Dbgloc (line, col) ->
      if col > 0 then Printf.sprintf "dbgloc %d, %d" line col
      else Printf.sprintf "dbgloc %d" line

let string_of_term st term =
  match term with
  | Ret None -> "ret"
  | Ret (Some v) -> Printf.sprintf "ret %s" (st v)
  | Tail_call { fn; args } ->
      Printf.sprintf "tailcall %s(%s)" (st fn) (string_of_args st args)
  | Jmp l -> Printf.sprintf "jmp @%s" l
  | Br (c, t, f) -> Printf.sprintf "jnz %s, @%s, @%s" (st c) t f
  | Hlt -> "hlt"

let emit_block write st (b : block) =
  write (Printf.sprintf "@%s\n" b.label);
  List.iter
    (fun inst -> write (string_of_inst st inst ^ "\n"))
    b.insts;
  write (string_of_term st b.term ^ "\n")

let emit_func write ~name st f =
  let params = string_of_binders f.params in
  let export = if f.export then "export " else "" in
  let retty =
    match f.retty with Some ty -> string_of_ty ty ^ " " | None -> ""
  in
  write (Printf.sprintf "%sfunction %s$%s(%s) {\n" export retty (name f.name) params);
  List.iter (emit_block write st) f.blocks;
  write "}\n\n"

let emit_data write ~name d =
  let export = if d.export then "export " else "" in
  let align =
    match d.align with
    | Some a -> Printf.sprintf "align %d " a
    | None -> ""
  in
  write (Printf.sprintf "%sdata $%s = %s{ " export (name d.name) align);
  let emit_item item =
    match item with
    | D_str s -> Printf.sprintf "b \"%s\"" s
    | D_byte n -> Printf.sprintf "b %d" n
    | D_half n -> Printf.sprintf "h %d" n
    | D_word n -> Printf.sprintf "w %ld" n
    | D_long n -> Printf.sprintf "l %Ld" n
    | D_ref (sym, off) ->
        if off = 0L then Printf.sprintf "l $%s" (name sym)
        else Printf.sprintf "l $%s + %Ld" (name sym) off
  in
  (match d.items with
  | [] -> ()
  | first :: rest ->
      write (emit_item first);
      List.iter (fun item -> write ", "; write (emit_item item)) rest);
  write " }\n\n"

let emit_module ?(pic = true) ?dbgfile ?(name = Fun.id) write { datas; funcs } =
  let locals = Hashtbl.create 32 in
  List.iter
    (fun (d : data) -> if not d.export then Hashtbl.replace locals d.name ())
    datas;
  List.iter
    (fun (f : func) -> if not f.export then Hashtbl.replace locals f.name ())
    funcs;
  let is_local s = Hashtbl.mem locals s in
  let st = string_of_t ~is_local ~pic ~name in
  Option.iter (fun path -> write (Printf.sprintf "dbgfile \"%s\"\n\n" (String.escaped path))) dbgfile;
  List.iter (emit_data write ~name) datas;
  List.iter (emit_func write ~name st) funcs

let to_string ?pic ?dbgfile ?name m =
  let buffer = Buffer.create 4096 in
  emit_module ?pic ?dbgfile ?name (Buffer.add_string buffer) m;
  Buffer.contents buffer

module Names = struct
  type t = { temp_counter : int; label_counter : int }
end

(* QBE's parser caps phi incoming edges at NPred = 63 (vendor/qbe/parse.c).
   Split any block with wide phis into a balanced tree of trampoline blocks
   of at most [max_phi_preds] predecessors each so arbitrary-width OCaml
   switches compile cleanly under unmodified upstream QBE. *)
let max_phi_preds = 50

let block_has_wide_phi (blk : block) =
  List.exists
    (function
      | Phi (_, _, args) -> List.length args > max_phi_preds
      | _ -> false)
    blk.insts

let chunk_list k xs =
  let rec go cur cur_n acc = function
    | [] ->
        let acc = if cur = [] then acc else List.rev cur :: acc in
        List.rev acc
    | x :: rest ->
        if cur_n = k then go [ x ] 1 (List.rev cur :: acc) rest
        else go (x :: cur) (cur_n + 1) acc rest
  in
  go [] 0 [] xs

let rec split_wide_phis ~fresh_label ~fresh_temp (blocks : block list) : block list =
  match List.find_opt block_has_wide_phi blocks with
  | None -> blocks
  | Some (target : block) ->
      let target_lbl = target.label in
      let phis, non_phis = List.partition_map (function
        | Phi (ty, dst, args) -> Either.Left (ty, dst, args)
        | inst -> Either.Right inst) target.insts in
      let slices = Hashtbl.create 64 in
      let predecessors = List.concat_map (fun (_, _, args) ->
        List.filter_map (fun (label, _) ->
          if Hashtbl.mem slices label then None
          else (Hashtbl.add slices label ""; Some label)) args) phis in
      let groups = List.map (fun labels ->
        let group = fresh_label "phisplit" in
        List.iter (fun label -> Hashtbl.replace slices label group) labels;
        group) (chunk_list max_phi_preds predecessors) in
      let new_phi_args = Array.make (List.length phis) [] in
      let split_blocks = List.map (fun label ->
        let insts = List.filter_mapi (fun idx (ty, _, args) ->
          match List.filter (fun (pred, _) -> Hashtbl.find slices pred = label) args with
          | [] -> None
          | sub_args ->
              let tmp = fresh_temp "phisp" in
              new_phi_args.(idx) <- (label, tmp) :: new_phi_args.(idx);
              Some (match sub_args with
                | [_, value] -> Copy (ty, tmp, value)
                | _ -> Phi (ty, tmp, sub_args))) phis in
        { label; insts; term = Jmp target_lbl }) groups in
      let reduced_phis = List.mapi (fun idx (ty, dst, _) ->
        Phi (ty, dst, List.rev new_phi_args.(idx))) phis in
      let rewrite_edge from_lbl dst_lbl =
        if dst_lbl = target_lbl then Option.value ~default:dst_lbl (Hashtbl.find_opt slices from_lbl)
        else dst_lbl
      in
      let rewrite_term from_lbl = function
        | Jmp l -> Jmp (rewrite_edge from_lbl l)
        | Br (c, t, f) ->
            Br (c, rewrite_edge from_lbl t, rewrite_edge from_lbl f)
        | (Ret _ | Tail_call _ | Hlt) as term -> term
      in
      let blocks' =
        List.concat_map
          (fun blk ->
            let term = rewrite_term blk.label blk.term in
            if String.equal blk.label target_lbl then
              split_blocks
              @ [ { blk with insts = reduced_phis @ non_phis; term } ]
            else [ { blk with term } ])
          blocks
      in
      split_wide_phis ~fresh_label ~fresh_temp blocks'

let temp_used_once blocks =
  let counts = Hashtbl.create 32 in
  let use = function
    | Temp id ->
        let n = Option.value ~default:0 (Hashtbl.find_opt counts id) in
        Hashtbl.replace counts id (n + 1)
    | Int _ | Global _ | Extern _ -> ()
  in
  let use_call call =
    use call.fn;
    List.iter (fun (_, arg) -> use arg) call.args
  in
  let use_inst = function
    | Binop (_, _, _, a, b) | Cmp (_, _, _, a, b)
    | Fcmp (_, _, _, a, b) | Store (_, a, b) -> use a; use b
    | Neg (_, _, a) | Cast (_, _, a) | Extsw (_, a) | Sltof (_, _, a)
    | Dtosi (_, _, a) | Copy (_, _, a) | Load (_, _, _, a)
    | Atincw a | Atdecw (_, a)
    | Alloc8 (_, a) -> use a
    | Phi (_, _, edges) -> List.iter (fun (_, arg) -> use arg) edges
    | Call (_, _, call) | Call_void call -> use_call call
    | Dbgloc _ -> ()
  in
  List.iter (fun (block : block) ->
    List.iter use_inst block.insts;
    match block.term with
    | Br (cond, _, _) -> use cond
    | Ret value -> Option.iter use value
    | Tail_call call -> use_call call
    | Hlt | Jmp _ -> ()) blocks;
  fun id -> Hashtbl.find_opt counts id = Some 1

(* Branch directly from the arms of a short circuit when the joined value
   is used only as a test. Visit the outer joins first so the new tests
   can also be pushed into inner joins. *)
let shortcut_boolean_joins ~fresh_temp blocks =
  let by_label = Hashtbl.create 32 in
  let incoming = Hashtbl.create 32 in
  let phi_sources = Hashtbl.create 32 in
  let count map label = Option.value ~default:0 (Hashtbl.find_opt map label) in
  let change map label n = Hashtbl.replace map label (count map label + n) in
  let edges n = function
    | Jmp label -> change incoming label n
    | Br (_, yes, no) -> change incoming yes n; change incoming no n
    | Ret _ | Tail_call _ | Hlt -> ()
  in
  List.iter (fun (block : block) ->
    Hashtbl.add by_label block.label block;
    edges 1 block.term;
    List.iter (function
      | Phi (_, _, args) -> List.iter (fun (label, _) -> change phi_sources label 1) args
      | _ -> ()) block.insts) blocks;
  let used_once = lazy (temp_used_once blocks) in
  List.iter (fun (original : block) ->
    let block = Hashtbl.find by_label original.label in
    match block.insts, block.term with
    | [Phi (Long, Temp value, (_ :: _ as args));
       Cmp (Ne, Long, Temp test, Temp tested, Int 1L)],
      Br (Temp condition, yes, no)
      when tested = value && test = condition
        && count phi_sources block.label = 0
        && List.length args = count incoming block.label
        && Lazy.force used_once value
        (* Newly introduced tests are local to their terminator. *)
        && (block != original || Lazy.force used_once test)
        && List.for_all (fun (label, _) ->
          (Hashtbl.find by_label label).term = Jmp block.label) args ->
        edges (-1) block.term;
        List.iter (fun (label, arg) ->
          let pred = Hashtbl.find by_label label in
          let pred = match arg with
            | Int n -> { pred with term = Jmp (if n = 1L then no else yes) }
            | _ ->
                let test = fresh_temp "cond" in
                { pred with insts = pred.insts @ [Cmp (Ne, Long, test, arg, Int 1L)];
                            term = Br (test, yes, no) }
          in
          change phi_sources label (-1);
          edges 1 pred.term;
          Hashtbl.replace by_label label pred) args;
        Hashtbl.remove by_label block.label
    | _ -> ()) (List.rev blocks);
  List.filter_map (fun (block : block) -> Hashtbl.find_opt by_label block.label) blocks

(* Lower a comparison followed by retagging and an immediate branch directly
   to a branch on its 0/1 result. A phi, return, or any other use in a
   successor can still require the tagged value. *)
let fuse_tagged_branches blocks =
  let booleans = Hashtbl.create 32 in
  let rec record = function
    | Cmp (_, _, result, _, _)
      :: Binop (Shl, Long, shifted, raw, Int 1L)
      :: Binop (Add, Long, Temp tag, shift, Int 1L) :: rest
      when raw = result && shift = shifted ->
        Hashtbl.replace booleans tag (raw, shifted);
        record rest
    | _ :: rest -> record rest
    | [] -> ()
  in
  List.iter (fun (block : block) -> record block.insts) blocks;
  let uses = lazy (temp_used_once blocks) in
  let used_once = function
    | Temp id -> Lazy.force uses id
    | _ -> false
  in
  let dead = Hashtbl.create 16 in
  let rewrite (block : block) =
    match block.term with
    | Br (cond, yes, no) ->
        (match List.rev block.insts with
        | Cmp (Ne, Long, test, (Temp tag as tagged), Int 1L) :: earlier
          when test = cond ->
            (match Hashtbl.find_opt booleans tag with
            | Some (raw, (Temp shift as shifted)) when used_once test ->
                if used_once tagged && used_once shifted then begin
                  Hashtbl.replace dead tag ();
                  Hashtbl.replace dead shift ()
                end;
                { block with insts = List.rev earlier; term = Br (raw, yes, no) }
            | _ -> block)
        | _ -> block)
    | _ -> block
  in
  if Hashtbl.length booleans = 0 then blocks
  else
    let blocks = List.map rewrite blocks in
    let live_inst = function
      | Binop (_, _, Temp dst, _, _) -> not (Hashtbl.mem dead dst)
      | _ -> true
    in
    List.map (fun (block : block) ->
      { block with insts = List.filter live_inst block.insts }) blocks

let optimize_blocks ?(optimize = true) (names : Names.t) blocks =
  let temps = ref names.temp_counter and labels = ref names.label_counter in
  let fresh counter base =
    let name = Printf.sprintf "%s.%d" base !counter in
    incr counter;
    name
  in
  let fresh_label = fresh labels in
  let fresh_temp base = Temp (fresh temps base) in
  let blocks =
    if optimize then
      blocks |> shortcut_boolean_joins ~fresh_temp |> fuse_tagged_branches
      |> Qbe_merge.run ~fresh_label ~fresh_temp
      |> split_wide_phis ~fresh_label ~fresh_temp
    else
      split_wide_phis ~fresh_label ~fresh_temp blocks
  in
  blocks, { Names.temp_counter = !temps; label_counter = !labels }
