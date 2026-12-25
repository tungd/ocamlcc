let () =
  let il =
    match Pipeline.compile_source (Pipeline.Request.create ~filename:"local_scalars.ml" ~modname:"Local_scalars") {|
      let array (a : float array) i =
        let x = a.(i) in
        let y = x +. 2. in
        a.(i) <- y *. 3.
      let arithmetic (x : float) =
        let y = x +. 2. in
        y *. 3.
      let to_int x =
        let x = float_of_int x in
        int_of_float (abs_float (-.x *. 2.))
      let compare (x : float) =
        let y = x +. 2. in y < 0.
      type mixed = { mutable total : float; count : int }
      type flat = { mutable total : float; time : float }
      let update_ref (r : float ref) delta = r := !r +. delta
      let update_mixed (r : mixed) delta = r.total <- r.total +. delta
      let update_flat (r : flat) delta = r.total <- r.total +. delta
      let update_and_observe (r : mixed) delta =
        let result = r.total +. delta in
        r.total <- result;
        result
      let boxed_int x =
        let y = Int32.of_int x in
        let z = Int32.add y 1l in
        Int32.mul z 2l
    |} with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let count name symbol expected =
    let find value pos = Str.search_forward (Str.regexp_string value) il pos in
    let start = find ("function l $ocamlcc_Local_scalars." ^ name ^ "(") 0 in
    let finish = find "\n}" start in
    let rec loop count pos =
      match find ("call extern $" ^ symbol ^ "(") pos with
      | index when index < finish -> loop (count + 1) (index + 1)
      | _ | exception Not_found -> count
    in
    let actual = loop 0 start in
    if actual <> expected then
      failwith (Printf.sprintf "%s: %s count %d, expected %d" name symbol actual expected)
  in
  count "array" "ocamlcc_alloc_float" 0;
  count "arithmetic" "ocamlcc_alloc_float" 1;
  count "to_int" "ocamlcc_alloc_float" 0;
  count "compare" "ocamlcc_alloc_float" 0;
  count "boxed_int" "ocamlcc_alloc_custom" 1;
  count "update_ref" "ocamlcc_store_boxed_float" 1;
  count "update_ref" "ocamlcc_alloc_float" 0;
  count "update_mixed" "ocamlcc_store_boxed_float" 1;
  count "update_mixed" "ocamlcc_alloc_float" 0;
  count "update_flat" "ocamlcc_alloc_float" 0;
  count "update_and_observe" "ocamlcc_store_boxed_float" 0;
  count "update_and_observe" "ocamlcc_alloc_float" 1

let () =
  let il =
    match Pipeline.compile_source (Pipeline.Request.create ~filename:"numeric_loops.ml" ~modname:"Numeric_loops") {|
      let rec float_loop n (acc : float) =
        if n <= 0 then acc else float_loop (n - 1) (acc +. 2.)
      let positive_zero x = x +. 0.
      let negative_zero x = x +. (-0.)
      let rec integer_loop n (acc : int64) =
        if n <= 0 then acc else integer_loop (n - 1) (Int64.add acc 2L)
      let rec word_loop n (acc : int32) =
        if n <= 0 then acc else word_loop (n - 1) (Int32.add acc 2l)
      let rec array_loop (a : float array) i (acc : float) =
        if i = 0 then acc else array_loop a (i - 1) (acc +. a.(i - 1))
      let float_slot (a : float array) =
        let sum = ref 0. in
        for i = 0 to Array.length a - 1 do sum := !sum +. a.(i) done;
        !sum
      let word_slot n =
        let sum = ref 0l in
        for i = 0 to n - 1 do sum := Int32.add !sum (Int32.of_int i) done;
        !sum
      let long_slot n =
        let sum = ref 0L in
        for i = 0 to n - 1 do sum := Int64.add !sum (Int64.of_int i) done;
        !sum
      let native_slot n =
        let sum = ref 0n in
        for i = 0 to n - 1 do sum := Nativeint.add !sum (Nativeint.of_int i) done;
        !sum
      let byte_slot bytes n =
        let word = ref 0l in
        for _i = 1 to n do word := Bytes.get_int32_ne bytes 0 done;
        Int32.to_int !word
      let bigarray_slot (a : (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t) =
        let word = ref 0L in
        for i = 0 to Bigarray.Array1.dim a - 1 do word := Bigarray.Array1.get a i done;
        Int64.to_int !word
      let reset_slot n =
        let sum = ref 0L in
        for i = 1 to n do
          sum := (if i land 3 = 0 then 0L else Int64.add !sum 3L)
        done;
        Int64.to_int !sum
      let boxed_reset_slot n =
        let sum = ref 0L in
        for i = 1 to n do
          sum := (if i land 3 = 0 then 0L else Int64.add !sum 3L)
        done;
        !sum
      external observe_box : float -> unit = "numeric_observe_box"
      let named_update n =
        let sum = ref 0. in
        for i = 1 to n do
          let next = !sum +. float_of_int i in
          ignore (int_of_float (next -. !sum));
          sum := next
        done;
        int_of_float !sum
      let observed_update n =
        let sum = ref 0. in
        for i = 1 to n do
          let next = !sum +. float_of_int i in
          observe_box next;
          sum := next
        done;
        !sum
      let boxed_slot n =
        let sum = ref 0. in
        for _i = 1 to n do
          sum := !sum +. 2.;
          observe_box !sum
        done;
        !sum
      let rec boxed_loop n (acc : float) =
        observe_box acc;
        if n <= 0 then acc else boxed_loop (n - 1) (acc +. 2.)
    |} with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let body name =
    let find text pos = Str.search_forward (Str.regexp_string text) il pos in
    let start = find ("function l $ocamlcc_Numeric_loops." ^ name ^ "(") 0 in
    let finish = find "\n}" start in
    String.sub il start (finish - start)
  in
  let check name phi allocator expected =
    let il = body name in
    let find text pos = Str.search_forward (Str.regexp_string text) il pos in
    let rec count pos =
      match find ("call extern $" ^ allocator ^ "(") pos with
      | i -> 1 + count (i + 1)
      | exception Not_found -> 0
    in
    if count 0 <> expected then failwith (name ^ ": wrong number of boxes");
    match find phi 0 with
    | _ -> ()
    | exception Not_found -> failwith (name ^ ": expected " ^ phi)
  in
  check "float_loop" " =d phi " "ocamlcc_alloc_float" 1;
  check "positive_zero" " =d cast 0" "ocamlcc_alloc_float" 1;
  check "negative_zero" " =d loadd " "ocamlcc_alloc_float" 1;
  check "integer_loop" " =l add " "ocamlcc_alloc_custom" 1;
  check "word_loop" " =w phi " "ocamlcc_alloc_custom" 1;
  check "array_loop" " =d phi " "ocamlcc_alloc_float" 1;
  check "float_slot" "stored " "ocamlcc_alloc_float" 1;
  check "word_slot" "storew " "ocamlcc_alloc_custom" 1;
  check "long_slot" "storel " "ocamlcc_alloc_custom" 1;
  check "native_slot" "storel " "ocamlcc_alloc_custom" 1;
  check "byte_slot" "storew " "ocamlcc_alloc_custom" 0;
  check "bigarray_slot" "ocamlcc_ba_get_int64" "ocamlcc_alloc_custom" 0;
  check "reset_slot" "storel " "ocamlcc_alloc_custom" 0;
  check "boxed_reset_slot" "storel " "ocamlcc_alloc_custom" 1;
  check "named_update" "stored " "ocamlcc_alloc_float" 0;
  check "observed_update" "call extern $numeric_observe_box(" "ocamlcc_alloc_float" 1;
  check "boxed_slot" "call extern $numeric_observe_box(" "ocamlcc_alloc_float" 1;
  check "boxed_loop" "call extern $numeric_observe_box(" "ocamlcc_alloc_float" 1

let () =
  let open Lambda in
  let loc = Debuginfo.Scoped_location.Loc_unknown in
  let array = Ident.create_local "table" and i = Ident.create_local "i" in
  let value n = Lconst (Const_int n) in
  let loop ~mutability index =
    let init = Lprim (Pmakearray (Pintarray, mutability), [value 9], loc) in
    let read = Lprim (Parrayrefs Pintarray, [Lvar array; index], loc) in
    Llet (Strict, Pgenval, array, init, Lfor (i, value 1, value 0, Asttypes.Upto, read))
  in
  (match Lambda_loop_loads.run (loop ~mutability:Immutable (value 0)) with
   | Llet (_, _, _, _, Llet (_, Pintval, id, Lprim (Parrayrefu Pintarray, _, _),
      Lfor (_, _, _, _, Lvar result))) -> assert (Ident.same id result)
   | _ -> failwith "expected a proven immutable array load before the loop");
  let check_preserved mutability index =
    let original = loop ~mutability index in
    assert (Lambda_loop_loads.run original = original)
  in
  check_preserved Immutable (value 1);
  check_preserved Mutable (value 0);
  check_preserved Immutable (Lvar i)

let () =
  let il =
    match Pipeline.compile_source (Pipeline.Request.create ~filename:"math_loops.ml" ~modname:"Math_loops") {|
      external sqrt : float -> float = "caml_sqrt_float"
      external exp : float -> float = "caml_exp_float"
      external log : float -> float = "caml_log_float"
      external ( ** ) : float -> float -> float = "caml_power_float"
      let rec math_loop n (acc : float) (x : float) =
        if n <= 0 then acc
        else math_loop (n - 1) (acc +. sqrt (exp x +. log (x ** 2.5))) x
    |} with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let start = Str.search_forward (Str.regexp_string "function l $ocamlcc_Math_loops.math_loop(") il 0 in
  let finish = Str.search_forward (Str.regexp_string "\n}") il start in
  let body = String.sub il start (finish - start) in
  let count_calls symbol =
    let pat = Str.regexp_string ("call extern $" ^ symbol ^ "(") in
    let rec loop acc pos =
      match Str.search_forward pat body pos with
      | index -> loop (acc + 1) (index + 1)
      | exception Not_found -> acc
    in
    loop 0 0
  in
  List.iter (fun sym ->
    if count_calls sym <> 1 then
      failwith (Printf.sprintf "math_loop: expected 1 direct call to %s, got %d" sym (count_calls sym)))
    ["exp"; "pow"; "log"; "sqrt"];
  List.iter (fun sym ->
    if count_calls sym <> 0 then
      failwith (Printf.sprintf "math_loop: unexpected boxed call to %s" sym))
    ["caml_exp_float"; "caml_power_float"; "caml_log_float"; "caml_sqrt_float"];
  if count_calls "ocamlcc_alloc_float" > 1 then
    failwith "math_loop: expected at most return-site float boxing"

let () =
  let contains text fragment =
    try ignore (Str.search_forward (Str.regexp_string fragment) text 0); true
    with Not_found -> false
  in
  let fn_body_d il name =
    let start = Str.search_forward (Str.regexp ("function d \\$" ^ Str.quote name ^ "(")) il 0 in
    let finish = Str.search_forward (Str.regexp_string "\n}") il start in
    String.sub il start (finish - start)
  in
  let fn_body il name =
    let start = Str.search_forward (Str.regexp ("function l \\$" ^ Str.quote name ^ "(")) il 0 in
    let finish = Str.search_forward (Str.regexp_string "\n}") il start in
    String.sub il start (finish - start)
  in
  let output =
    match Pipeline.compile_source
      { (Pipeline.Request.create ~filename:"const_float_fold.ml" ~modname:"Const_float_fold") with
        export_policy = Collect } {|
      let p, a1, a2 = 0.3275911, 0.254829592, (-0.284496736)
      let f x = (p *. x +. a1) *. (x ** 2.) +. a2 /. sqrt 2.
      let[@inline never] g x = x +. 1.
      let h x y =
        let add_a =
          let a = g x in
          fun z -> a +. z
        in
        add_a y
      let same_flt () =
        let x = 1.5 in
        x == 1.5
    |} with
    | Ok output -> output
    | Error error -> failwith error
  in
  if output.exports = [] then failwith "const_float_fold: expected exported functions";
  let il = output.ssa in
  let f_sig_pos = Str.search_forward (Str.regexp_string "function l $ocamlcc_Const_float_fold.f(l %") il 0 in
  let f_line_end = Str.search_forward (Str.regexp_string "\n") il f_sig_pos in
  let f_sig = String.sub il f_sig_pos (f_line_end - f_sig_pos) in
  if contains f_sig "," then failwith ("const_float_fold.f should take 1 param, not closure: " ^ f_sig);
  let f = fn_body_d il "ocamlcc_Const_float_fold.f_scalar" in
  if contains f "$pow(" then failwith "const_float_fold.f_scalar: unexpected pow call";
  if contains f "$sqrt(" then failwith "const_float_fold.f_scalar: unexpected sqrt call";
  if not (contains f " =d mul ") then failwith "const_float_fold.f_scalar: expected =d mul for x ** 2.";
  let h = fn_body il "ocamlcc_Const_float_fold.h" in
  if contains h "$arc_alloc(" then failwith "const_float_fold.h: unexpected closure allocation";
  let same = fn_body il "ocamlcc_Const_float_fold.same_flt" in
  if not (contains same "$flt.") then failwith "const_float_fold.same_flt: expected interned flt symbol";
  let flt0_pos = Str.search_forward (Str.regexp_string "$flt.") same 0 in
  let flt_sym_end = Str.search_forward (Str.regexp "[^a-zA-Z0-9_.]") same (flt0_pos + 1) in
  let flt0 = String.sub same flt0_pos (flt_sym_end - flt0_pos) in
  if not (contains (String.sub same flt_sym_end (String.length same - flt_sym_end)) flt0) then
    failwith "const_float_fold.same_flt: expected shared float constant symbol"

let () =
  let contains text fragment =
    try ignore (Str.search_forward (Str.regexp_string fragment) text 0); true
    with Not_found -> false
  in
  let fn_block_re pat il =
    let start = Str.search_forward (Str.regexp pat) il 0 in
    let finish = Str.search_forward (Str.regexp_string "\n}") il start in
    String.sub il start (finish - start)
  in
  let dir = Filename.temp_dir "ocamlcc-scalar-worker-" "" in
  Fun.protect ~finally:(fun () -> Sys_util.rm_rf dir) (fun () ->
    let prefix = Filename.concat dir "fprovider" in
    let provider =
      match Pipeline.compile_source
        { (Pipeline.Request.create ~filename:(prefix ^ ".ml") ~modname:"Fprovider") with
          output_prefix = Some prefix; emit_cmi = true; export_policy = Seal } {|
        let[@inline never] helper x =
          let u = x +. 1. in
          u *. u -. 0.5
        let[@inline never] pub_double x =
          let[@inline never] local_scale z = z *. 1.5 -. 0.25 in
          let a = helper (local_scale x) in
          let b = helper (local_scale (x +. 2.)) in
          a +. b
        let[@inline never] branched x =
          let u = x /. 1.5 in
          let v = if u < 0. then -.helper (-.u) else helper u in
          0.5 *. (1. +. v)
        let[@inline never] spanning_for x n =
          let y = x +. 1. in
          let acc = ref 0. in
          for i = 0 to n do acc := !acc +. y *. float_of_int i done;
          !acc *. y
        let[@inline never] branch_escape (sink : float option ref) x =
          let y = x +. 1. in
          if y < 0. then sink := Some y;
          y *. y
        let[@inline never] publish_double (sink : float option ref) x =
          let result = x +. 1. in
          sink := Some result;
          result
        let[@inline never] read_double (source : float ref) = !source
      |} with
      | Ok output -> output
      | Error error -> failwith error
    in
    let obj = prefix ^ ".o" in
    Out_channel.with_open_bin obj (fun out -> output_string out provider.ssa);
    Export_summary.publish_object ~unit_name:"Fprovider" ~cmi:(Option.get provider.interface) ~obj provider.exports;
    let exports_text = Sys_util.read_file (prefix ^ ".exports") in
    if not (contains exports_text "scalar=ocamlcc_Fprovider.pub_double_scalar__") then
      failwith ("expected scalar= entry in .exports:\n" ^ exports_text);
    let local_fn = fn_block_re "function d \\$ocamlcc_Fprovider\\.local_scale(" provider.ssa in
    if contains local_fn "$ocamlcc_alloc_float(" then
      failwith "local pure helper should not allocate float box";
    let helper_fn = fn_block_re "export function d \\$ocamlcc_Fprovider\\.helper_scalar__" provider.ssa in
    if contains helper_fn "$ocamlcc_alloc_float(" then
      failwith "exported helper_scalar should not allocate float box";
    let pub_fn = fn_block_re "export function d \\$ocamlcc_Fprovider\\.pub_double_scalar__" provider.ssa in
    if contains pub_fn "$ocamlcc_alloc_float(" then
      failwith "exported pub_double_scalar should not allocate float box";
    let worker name =
      fn_block_re ("export function d \\$ocamlcc_Fprovider\\." ^ name ^ "_scalar__") provider.ssa
    in
    List.iter (fun name ->
      if contains (worker name) "$ocamlcc_alloc_float(" then
        failwith (name ^ ": scalar-only local crosses control flow in a box"))
      ["branched"; "spanning_for"];
    if not (contains (worker "branch_escape") "$ocamlcc_alloc_float(") then
      failwith "the float escaping on one path needs a box";
    List.iter (fun name ->
      if contains provider.ssa ("export function d $ocamlcc_Fprovider." ^ name ^ "_scalar__") then
        failwith (name ^ ": must return the existing float box"))
      ["publish_double"; "read_double"];
    let consumer =
      match Pipeline.compile_source
        { (Pipeline.Request.create ~filename:"fconsumer.ml" ~modname:"Fconsumer") with
          include_dirs = [dir]; summaries = Some (Export_summary.Loader.create ()) } {|
        let loop_clos a x0 n =
          let[@inline never] inner x =
            let sum = ref 0. in
            for i = 0 to n - 1 do
              sum := !sum +. a.(i) *. x
            done;
            !sum
          in
          let acc = ref 0. in
          for i = 0 to n - 1 do
            acc := !acc +. Fprovider.pub_double (inner (x0 +. float_of_int i))
          done;
          !acc
      |} with
      | Ok output -> output.ssa
      | Error error -> failwith error
    in
    let inner_fn = fn_block_re "function d \\$ocamlcc_Fconsumer\\.inner(" consumer in
    if contains inner_fn "$ocamlcc_alloc_float(" then
      failwith "non-escaping scalar closure should not allocate float box";
    let caller_fn = fn_block_re "export function l \\$ocamlcc_Fconsumer\\.loop_clos(" consumer in
    if contains caller_fn "$arc_fiber_push" then
      failwith "direct scalar cross-module call should not push shadow stack";
    if not (contains caller_fn " =d call extern $ocamlcc_Fprovider.pub_double_scalar__") then
      failwith "consumer should call pub_double_scalar__";
    if not (contains caller_fn " =d call $ocamlcc_Fconsumer.inner(") then
      failwith "consumer should call local inner with Double ABI";
    let allocs = List.length (Str.split_delim (Str.regexp_string "call extern $ocamlcc_alloc_float(") caller_fn) - 1 in
    if allocs > 1 then
      failwith (Printf.sprintf "consumer loop should allocate at most 1 return float, got %d" allocs))
