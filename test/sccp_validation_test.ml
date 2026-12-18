open Anf_ir

let fold int_bits before =
  let id = Ident.create_local "n" in
  let input = { module_ident = Ident.create_persistent "Check_fold";
    code = Let (id, before, Halt (Var id)); locs = Ident.Map.empty;
    value_kinds = Ident.Map.empty; inline_bodies = Ident.Map.empty;
    inline_initializers = []; scalar_workers = Ident.Map.empty } in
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

(* Compare the target semantics with SCCP's sign-extended, 64-bit
   intermediate followed by a signed wrap. Mutating the logical shift
   removes the mask that prevents high sign bits from entering the result. *)
let rules ~mask bits =
  let open Printf in
  let padding = 64 - bits in
  let binop op =
    sprintf "(= (wrap (%s sx sy)) (extend (%s x y)))" op op
  in
  let order op =
    sprintf "(= (%s sx sy) (%s x y))" op op
  in
  let checks =
    List.map binop ["bvadd"; "bvsub"; "bvmul"; "bvand"; "bvor"; "bvxor"]
    @ List.map order ["="; "bvslt"; "bvsle"; "bvsgt"; "bvsge"]
    @ ["(= (wrap (bvneg sx)) (extend (bvneg x)))";
       sprintf "(=> (bvult y (_ bv%d %d)) (and %s %s (= (wrap (bvlshr masked sy)) (extend (bvlshr x y)))))"
         bits bits (binop "bvshl") (binop "bvashr")]
  in
  sprintf {|
(set-logic QF_BV)
(define-sort I () (_ BitVec %d))
(define-sort L () (_ BitVec 64))
(declare-const x I)
(declare-const y I)
(define-fun extend ((a I)) L ((_ sign_extend %d) a))
(define-fun wrap ((a L)) L
  (let ((pad (_ bv%d 64))) (bvashr (bvshl a pad) pad)))
(assert (let ((sx (extend x)) (sy (extend y)))
  (let ((masked %s))
    (not (and %s)))))
|} bits padding padding
    (if mask then sprintf "(bvand sx (bvsub (bvshl (_ bv1 64) (_ bv%d 64)) (_ bv1 64)))" bits
     else "sx")
    (String.concat "\n" checks)

let prove root =
  let require = function Ok x -> x | Error message -> failwith message in
  let solver = require (Proof_solver.create ~root ~timeout_ms:5000 ~export:None) in
  let run bits mask =
    let name = Printf.sprintf "SCCP%d" bits in
    let smt = rules ~mask bits in
    match require (Proof_solver.solve solver ~name ~inputs:["x","x";"y","y"] ~smt) with
    | Proved, _ when mask -> ()
    | Counterexample values, _ when not mask ->
        let x = int_of_string (List.assoc "x" values) in
        let y = int_of_string (List.assoc "y" values) in
        let before = Binop (Lsr, Int x, Int y) in
        let pad = 64 - bits in
        let shifted = Int64.shift_right_logical (Int64.of_int x) y in
        let result = Int64.(to_int (shift_right (shift_left shifted pad) pad)) in
        assert (fold bits before <> Some result);
        assert (Result.is_error (Sccp_validation.check ~int_bits:bits ~before ~result))
    | Unknown reason, _ -> failwith reason
    | _ -> failwith (name ^ " unexpected solver verdict")
  in
  List.iter (fun bits -> run bits true; run bits false) [31; 63]

let () =
  if Sys.getenv_opt "OCC_Z3" = None && Sys_util.find_in_path "z3" = None then
    print_endline "Skipping SMT rule checks (set OCC_Z3)"
  else Sys_util.with_temp_dir "sccp-validation-" prove
