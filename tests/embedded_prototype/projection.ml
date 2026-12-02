let[@inline never] first ((left, _) : (int * int) * int) = left

let run x y = first ((x, y), x)
