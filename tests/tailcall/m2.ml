let rec step n = M1.step step n

let wide n = M1.wide n n n n n n n n n

let () =
  assert (step 100 = 42);
  assert (wide 2 = 18)
