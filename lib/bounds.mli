val remove_redundant_checks :
  ?int_bits:int ->
  ?is_array_initializer:(Lambda.lambda -> bool) ->
  ?byte_access:(Lambda.lambda -> Builtins.Byte_access.t option) ->
  Lambda.lambda ->
  Lambda.lambda
(** Turn guarded indexing into unchecked indexing when current branch and
    loop bounds prove the entire access lies within its receiver. *)
