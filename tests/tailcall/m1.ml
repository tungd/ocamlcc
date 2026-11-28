let step next n =
  if n = 0 then 42 else next (n - 1)

let wide a b c d e f g h i =
  Sys.opaque_identity (a + b + c + d + e + f + g + h + i)
