let rec step n = M1.step step n

let wide n = M1.wide n n n n n n n n n

let () =
  assert (step 1_000_000 = 42);
  assert (wide 2 = 18)
