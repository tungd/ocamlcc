open Anf_ir

let fold int_bits before =
  let id = Ident.create_local "n" in
  let input = { module_ident = Ident.create_persistent "Check_fold";
    code = Let (id, before, Halt (Var id)); locs = Ident.Map.empty;
    value_kinds = Ident.Map.empty; inline_bodies = Ident.Map.empty;
    inline_initializers = [] } in
  match (Anf_sccp.run ~int_bits input).code with
  | Let (_, Atom (Int result), Halt (Int returned)) ->
      assert (result = returned);
      Some result
  | Let (_, unchanged, Halt (Var v)) when unchanged = before && Ident.same id v -> None
  | _ -> failwith "Unexpected transformation"

let check_width int_bits =
  let low = -(1 lsl (int_bits - 1)) in
  let high = (1 lsl (int_bits - 1)) - 1 in
  let check before result = Sccp_validation.check ~int_bits ~before ~result in
  let accepts before expected =
    assert (fold int_bits before = Some expected);
    assert (check before expected = Ok ());
    assert (Result.is_error (check before (expected lxor 1)))
  in
  let rejects before =
    assert (fold int_bits before = None);
    assert (Result.is_error (check before 0))
  in
  let binary op a b = Binop (op, Int a, Int b) in
  accepts (binary Add high 1) low;
  accepts (binary Sub low 1) high;
  accepts (binary Mul high 2) (-2);
  accepts (binary Div low (-1)) low;
  accepts (binary Mod (-7) 3) (-1);
  accepts (binary Asr low (int_bits - 1)) (-1);
  accepts (binary Lsr (-1) 1) high;
  accepts (binary Lsl 1 (int_bits - 1)) low;
  accepts (binary Compare_ints low high) (-1);
  accepts (binary (Cmp Lambda.Cgt) low high) 0;
  accepts (Unop (Neg, Int low)) low;
  accepts (Unop (Offset 1, Int high)) low;
  accepts (Unop (Not, Unit)) 1;
  accepts (IntSelect (Builtins.Max, Char 'a', Int (-1))) 97;
  rejects (binary Div 1 0);
  rejects (binary Mod 1 0);
  rejects (binary Lsl 1 int_bits);
  rejects (binary Asr 1 (-1));
  rejects (Unop (Not, Int 2))

let () = List.iter check_width [31; 63]

let () =
  Unix.putenv "OCC_VALIDATE_SCCP" "1";
  (* The embedded frontend excludes this input. Using it in hand-written
     ANF checks that the live pass actually invokes the validator. *)
  let malformed = Binop (Add, Int (1 lsl 30), Int 1) in
  match fold 31 malformed with
  | exception Failure message when String.starts_with ~prefix:"Invalid 31-bit SCCP fold" message -> ()
  | _ -> failwith "Invalid integer passed through validated SCCP"
