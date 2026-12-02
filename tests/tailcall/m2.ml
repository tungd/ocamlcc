let rec step n = M1.step step n

let wide n = M1.wide n n n n n n n n n

external arc_live : unit -> int = "ocamlcc_arc_live"

let wide_loop () =
  let owned = Bytes.of_string "kept by the closure" in
  let rec hop n a b c d e f g h =
    if n < 0 then Bytes.length owned
    else M1.wide_step hop n a b c d e f g h
  in
  hop 200_001 1 2 3 4 5 6 7 8

let () =
  assert (step 1_000_000 = 42);
  assert (wide 2 = 18);
  let before = arc_live () in
  assert (wide_loop () = 176);
  assert (arc_live () = before)
