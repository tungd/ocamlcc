let () =
  let source = {|
    let a1 f a = let r = f a in r, 0
    let a2 f a b = let r = f a b in r, 0
    let a3 f a b c = let r = f a b c in r, 0
    let a4 f a b c d = let r = f a b c d in r, 0
    let a5 f a b c d e = let r = f a b c d e in r, 0
    let jump f a = f a
  |} in
  let il =
    match Pipeline.compile_source (Pipeline.Request.create ~filename:"apply.ml" ~modname:"Apply") source with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let contains s =
    try ignore (Str.search_forward (Str.regexp_string s) il 0); true
    with Not_found -> false
  in
  List.iter (fun arity ->
    let symbol = "call extern $ocamlcc_apply" ^ arity in
    if not (contains (symbol ^ "_raw(")) then failwith ("missing " ^ symbol ^ "_raw");
    if contains (symbol ^ "(") then failwith ("unexpected host gate " ^ symbol))
    ["1"; "2"; "3"; "4"; "_n"];
  assert (contains "tailcall %clos_code.");
  assert (contains "call extern $ocamlcc_prepare_tail_call(")
