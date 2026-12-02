let step next n =
  if n = 0 then 42 else next (n - 1)

let wide a b c d e f g h i =
  Sys.opaque_identity (a + b + c + d + e + f + g + h + i)

let wide_step next n a b c d e f g h =
  if n = 0 then a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h
  else next (n - 1) b c d e f g h a
