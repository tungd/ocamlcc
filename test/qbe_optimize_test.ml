open Qbe_il

let () =
  let raw = Temp "raw" and shifted = Temp "shifted" in
  let tagged = Temp "tagged" and test = Temp "test" in
  let cmp = Cmp (Slt, Long, raw, Temp "x", Temp "y") in
  let start =
    { label = "start";
      insts = [cmp; Binop (Shl, Long, shifted, raw, Int 1L);
               Binop (Add, Long, tagged, shifted, Int 1L);
               Cmp (Ne, Long, test, tagged, Int 1L)];
      term = Br (test, "yes", "no") }
  in
  let finish label value = { label; insts = []; term = Ret (Some (Int value)) } in
  let tail = [finish "yes" 1L; finish "no" 0L] in
  let names = { Names.temp_counter = 0; label_counter = 0 } in
  let blocks, names_after = optimize_blocks names (start :: tail) in
  assert (names_after = names);
  assert (blocks = { start with insts = [cmp]; term = Br (raw, "yes", "no") } :: tail)

let release value = Call_void { fn = Extern "arc_release_val"; args = [Long, value] }
let () =
  let start = { label = "start"; insts = []; term = Br (Temp "guard", "left", "right") } in
  let arm label extra = {
    label; insts = Call_void { fn = Extern extra; args = [] }
      :: [release (Temp "owner"); release (Temp "other")];
    term = Ret (Some (Int 1L))
  } in
  let blocks = [start; arm "left" "left_probe"; arm "right" "right_probe"] in
  let blocks, _ = optimize_blocks { Names.temp_counter = 0; label_counter = 0 } blocks in
  let releases = List.fold_left (fun count block ->
    List.fold_left (fun count -> function
      | Call_void {fn = Extern "arc_release_val"; _} -> count + 1
      | _ -> count) count block.insts) 0 blocks in
  if releases <> 2 then failwith (Printf.sprintf "expected two shared release calls, got %d" releases)

let () =
  let start = { label = "start"; insts = []; term = Br (Temp "guard", "left", "right") } in
  let arm label value =
    { label; insts = [release value; release value; release value]; term = Ret None }
  in
  let blocks = [start; arm "left" (Temp "owner"); arm "right" (Temp "other")] in
  let blocks, _ = optimize_blocks { Names.temp_counter = 0; label_counter = 0 } blocks in
  let joins = List.filter_map (fun block ->
    match block.insts with Phi (Long, _, args) :: rest when List.length rest = 3 -> Some args | _ -> None)
    blocks in
  if joins <> [["left", Temp "owner"; "right", Temp "other"]] then
    failwith "sibling tails should share a single phi for the differing release operand"

let () =
  let start = { label = "start"; insts = []; term = Br (Temp "guard", "loop", "exn_err.1") } in
  let arm label =
    { label; insts = [release (Temp "owner"); release (Temp "other")]; term = Jmp "start" }
  in
  let names = { Names.temp_counter = 0; label_counter = 0 } in
  let blocks = [start; arm "loop"; arm "exn_err.1"] in
  assert (fst (optimize_blocks names blocks) = blocks);
  let arm label = { (arm label) with term = Ret None } in
  let blocks =
    [{ start with term = Br (Temp "guard", "left", "right") };
     { (arm "left") with insts = Dbgloc (1, 1) :: (arm "left").insts };
     arm "right"]
  in
  assert (fst (optimize_blocks names blocks) = blocks)
