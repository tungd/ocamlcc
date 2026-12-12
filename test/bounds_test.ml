let source = {|
let upwards (a : int array) =
  let total = ref 0 in
  for i = 0 to Array.length a - 1 do total := !total + a.(i) done;
  !total

let downwards bytes =
  for i = Bytes.length bytes - 1 downto 0 do Bytes.set bytes i 'a' done

let plus_one (a : int array) i =
  if i >= 0 && i < Array.length a - 1 then a.(i + 1) else 0

let exact_expression (a : int array) i =
  if 0 <= i + 1 && i + 1 < Array.length a then a.(i + 1) else 0

let last (a : int array) =
  let len = Array.length a in
  if len > 0 then a.(len - 1) else 0

let transitive (a : int array) i j =
  if 0 <= i && i <= j && j < Array.length a then a.(i) else 0

let can_wrap_low (a : int array) i =
  if i >= 0 && i + 1 < Array.length a then a.(i + 1) else 0

let can_wrap_high (a : int array) i =
  if i <= Array.length a && 0 <= i - 1 then a.(i - 1) else 0

let word bytes i =
  if 0 <= i && i <= Bytes.length bytes - 4 then Bytes.get_int32_ne bytes i
  else 0l

let incomplete_word bytes i =
  if 0 <= i && i < Bytes.length bytes then Bytes.get_int32_ne bytes i
  else 0l
|}

let compile mode =
  let request =
    { (Pipeline.Request.create ~filename:"bounds_test.ml" ~modname:"Bounds_test") with
      mode; stdlib_dir = Some Config.standard_library }
  in
  match Pipeline.compile_source request source with
  | Ok { Pipeline.Output.ssa; _ } -> ssa
  | Error error -> failwith error

let raises_bounds ssa name expected =
  let find needle from = Str.search_forward (Str.regexp_string needle) ssa from in
  let entry = find ("function l $ocamlcc_Bounds_test." ^ name ^ "(") 0 in
  let finish = find "\n}" entry in
  let guarded = match find "ocamlcc_raise_invalid_arg_oob" entry with
    | index -> index < finish
    | exception Not_found -> false
  in
  if guarded <> expected then failwith ("incorrect bounds-check decision for " ^ name)

let () =
  let release = compile Build_mode.Release in
  List.iter (fun name -> raises_bounds release name false)
    ["upwards"; "downwards"; "plus_one"; "exact_expression"; "last"; "transitive"; "word"];
  List.iter (fun name -> raises_bounds release name true)
    ["can_wrap_low"; "can_wrap_high"; "incomplete_word"];
  raises_bounds (compile Build_mode.Debug) "upwards" true

let () =
  let source = {|
    external length : int array -> int = "%array_length"
    external get : int array -> int -> int = "%array_safe_get"
    external ( + ) : int -> int -> int = "%addint"
    external ( >= ) : int -> int -> bool = "%greaterequal"
    external ( <= ) : int -> int -> bool = "%lessequal"
    external ( < ) : int -> int -> bool = "%lessthan"
    external ( && ) : bool -> bool -> bool = "%sequand"
    let edge a i =
      if i >= 0 && i <= 1073741823 && i + 1 < length a then get a (i + 1)
      else 0
  |} in
  let file = Filename.temp_file "bounds_embedded_" ".ml" in
  Fun.protect ~finally:(fun () -> Sys.remove file) (fun () ->
    Out_channel.with_open_text file (fun out -> output_string out source);
    let request = Pipeline.Request.create ~filename:file ~modname:"Bounds_embedded" in
    match Pipeline.compile_embedded_file request with
    | Error error -> failwith error
    | Ok library ->
        let checked = Str.regexp "ocamlcc_embedded_array_get([^\n]+, true)" in
        (match Str.search_forward checked library.Embedded_c.source 0 with
         | _ -> ()
         | exception Not_found -> failwith "a wrapping 31-bit index lost its embedded bounds check"))

(* Replay certificates outside the optimizer. Neither the search graph nor
   the compiler's arithmetic helpers participate in validation. *)
let certified bits =
  let open Lambda in
  let i = Ident.create_local "index" and a = Ident.create_local "array" in
  let loc = Debuginfo.Scoped_location.Loc_unknown in
  let prim op args = Lprim (op, args, loc) in
  let constant n = Lconst (Const_int n) in
  let length = prim (Parraylength Pintarray) [Lvar a] in
  let last = prim Psubint [length; constant 1] in
  let lower = prim (Pintcomp Cge) [Lvar i; constant 0] in
  let upper = prim (Pintcomp Clt) [Lvar i; last] in
  let next = prim (Poffsetint 1) [Lvar i] in
  let access = prim (Parrayrefs Pintarray) [Lvar a; next] in
  let program = Lifthenelse (prim Psequand [lower; upper], access, constant 0) in
  let seen = ref [] in
  let on_validated goal proof = seen := (goal, proof) :: !seen in
  let lowered = Bounds.remove_redundant_checks ~int_bits:bits ~on_validated program in
  match lowered, !seen with
  | Lifthenelse (_, Lprim (Parrayrefu Pintarray, _, _), _), [certificate] -> certificate
  | _ -> failwith "each eliminated check needs a replayable bounds certificate"

let () =
  let open Bounds.Certificate in
  List.iter (fun bits ->
    let goal, proof = certified bits in
    assert (goal.int_bits = bits && goal.width = 1);
    assert (verify goal proof);
    assert (not (verify {goal with facts = []} proof));
    assert (not (verify {goal with width = 4} proof));
    assert (not (verify {goal with int_bits = 32} proof));
    let lower = proof.lower in
    assert (not (verify goal {proof with lower = {lower with offsets = []}}));
    assert (not (verify goal {proof with upper = lower}));
    let step = List.hd lower.path in
    let forged = {step with weight = Int64.min_int} :: List.tl lower.path in
    assert (not (verify goal {proof with lower = {lower with path = forged}}))
  ) [31; 63]

let () =
  let open Bounds.Certificate in
  let zero = Symbol.Zero and i = Symbol.Path (Path.Local (Ident.create_local "i")) in
  let next = Symbol.Offset (i, 1L) in
  let length = Term.Symbol (Length (Array, Path.Local (Ident.create_local "a"))) in
  let facts = [
    {left = Constant 0; right = Symbol i; bound = 0L};
    {left = Symbol i; right = Constant 1073741823; bound = 0L};
    {left = Symbol next; right = length; bound = -1L}
  ] in
  let goal = {int_bits = 63; facts; index = Symbol next; length; width = 1} in
  let edge destination weight = {destination; weight} in
  let proof = {
    lower = {offsets = [next, [edge i 1073741823L]]; path = [edge i (-1L); edge zero 0L]};
    upper = {offsets = []; path = [edge next (-1L)]}
  } in
  assert (verify goal proof);
  (* The same path admits i = 2^30 - 1 on the embedded target. *)
  assert (not (verify {goal with int_bits = 31} proof));

  (* A path of valid range axioms must never wrap its running sum.
     Otherwise going around a positive cycle would establish 0 <= i. *)
  let half = Int64.shift_left 1L 62 in
  let lower = {offsets = []; path = [edge zero half; edge i (Int64.pred half); edge zero half]} in
  let upper = {offsets = []; path = [edge i 1073741823L]} in
  let goal = {goal with facts = List.tl facts; index = Symbol i; length = Constant 1073741824} in
  assert (not (verify goal {lower; upper}));

  let direct = {offsets = []; path = []} in
  List.iter (fun width ->
    let goal = {goal with facts = []; index = Constant 0; length = Constant width; width} in
    let proof = {lower = direct; upper = direct} in
    assert (verify goal proof);
    assert (not (verify {goal with length = Constant (width - 1)} proof))
  ) [1;2;4;8]
