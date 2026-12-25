let advance used size limit =
  if used < 0 || size < 0 || used > limit - size then None
  else Some (used + size)

let padding size = (512 - size mod 512) mod 512

let octal_digit current digit limit =
  if current > (limit - digit) / 8 then None
  else Some (current * 8 + digit)

let pax_end at space length size =
  if length <= space - at + 2 || length > size - at then None
  else Some (at + length)
