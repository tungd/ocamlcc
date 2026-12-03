val strongly_connected_components :
  iter_successors:('a -> ('a -> unit) -> unit) -> 'a list -> 'a list list
(** Tarjan's algorithm. Vertices use structural equality, and components
    are returned in completion order. *)

type 'a visit = Pending | Visiting | Visited of 'a

module Reachability (Nodes : Set.S) : sig
  val collect : expand:(Nodes.elt -> Nodes.elt list -> Nodes.elt list) -> Nodes.elt list -> Nodes.t
  (** [expand] adds a node's successors to the pending worklist. *)
end

module Ready : sig
  type 'vertex t
  val create : compare:('a -> 'a -> int) -> dependencies:('a -> 'a list) -> 'a list -> 'a t
  (** Dependencies outside the vertex set have already been scheduled. *)
  val is_empty : 'a t -> bool
  val take : 'a t -> 'a option
  val complete : 'a t -> 'a -> unit
end

val dependency_order :
  ?active:'key list ->
  key:('edge -> 'key) ->
  resolve:('node visit -> 'edge -> (('node * 'edge list) option, 'error) result) ->
  'edge list -> ('node list, 'error) result
(** Visit edges in declaration order and emit each resolved node after its
    dependencies. The resolver validates every edge and returns children only
    for a pending node. *)
