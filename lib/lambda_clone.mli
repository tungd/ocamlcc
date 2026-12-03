val specialize :
  copy:(Lambda.lfunction -> Lambda.lfunction) ->
  budget:int ->
  inline_limit:int ->
  Lambda.lambda ->
  Lambda.lambda
(** Specialize saturated local calls with an invariant callback or integer.
    Nonrecursive functions above [inline_limit] can share a clone across
    repeated calls. [copy] gives a function fresh binders and static exits. *)
