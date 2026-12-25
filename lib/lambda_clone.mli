module Template : sig
  type t = {
    def : Lambda.lfunction;  (** closed *)
    link : Lambda.lambda -> Lambda.lambda;  (** ties an accepted copy to its unit *)
  }
end

val specialize :
  copy:(Lambda.lfunction -> Lambda.lfunction) ->
  template:(Lambda.lambda -> Template.t option) ->
  template_budget:int ->
  budget:int ->
  inline_limit:int ->
  Lambda.lambda ->
  Lambda.lambda
(** Specialize saturated local calls with an invariant callback or integer.
    Nonrecursive functions above [inline_limit] can share a clone across
    repeated calls. [template] finds the body of a callee in another unit. A
    copy is kept when it calls every known callback directly. [copy] gives a function fresh binders and static exits. *)
