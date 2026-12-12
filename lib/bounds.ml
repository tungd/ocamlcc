open Lambda

module Width = struct
  type t = { minimum : int64; maximum : int64 }

  let of_bits bits =
    let limit = Int64.shift_left 1L (bits - 1) in
    { minimum = Int64.neg limit; maximum = Int64.pred limit }

  let wrap bits n =
    let excess = 64 - bits in
    Int64.(shift_right (shift_left n excess) excess |> to_int)
end

module Path = struct
  type t = Local of Ident.t | Field of t * int
end

module Length = struct
  type t = Array | Bytes | Bigarray
end

module Symbol = struct
  type t =
    | Zero
    | Path of Path.t
    | Length of Length.t * Path.t
    | Offset of t * int64

  let compare = Stdlib.compare
end

module Term = struct
  type t = Constant of int | Symbol of Symbol.t | Sized_array of Path.t * int

  let path = function
    | Symbol (Path path) | Sized_array (path, _) -> Some path
    | Constant _ | Symbol _ -> None

  let parts = function
    | Constant n -> Symbol.Zero, Int64.of_int n
    | Symbol symbol -> symbol, 0L
    | Sized_array (path, _) -> Symbol.Path path, 0L
end

let add_exact x y =
  let sum = Int64.add x y in
  if (y >= 0L && sum >= x) || (y < 0L && sum < x) then Some sum
  else None

(* The numerical checker takes only the lexical hypotheses and a pair of
   explicit derivations. It never queries Graph, even for offset proofs. *)
module Certificate = struct
  module Path = Path
  module Length = Length
  module Symbol = Symbol
  module Term = Term

  type fact = { left : Term.t; right : Term.t; bound : int64 }
  type goal = {
    int_bits : int;
    facts : fact list;
    index : Term.t;
    length : Term.t;
    width : int;
  }

  type step = { destination : Symbol.t; weight : int64 }
  type proof = { offsets : (Symbol.t * step list) list; path : step list }
  type t = { lower : proof; upper : proof }

  (* Check before addition, independently of the searcher's overflow test. *)
  let add x y =
    if (y > 0L && x > Int64.sub Int64.max_int y)
       || (y < 0L && x < Int64.sub Int64.min_int y)
    then None else Some (Int64.add x y)

  let verify goal certificate =
    (goal.int_bits = 31 || goal.int_bits = 63)
    && List.mem goal.width [1; 2; 4; 8]
    && (match goal.length with
        | Term.Constant n -> n >= 0
        | Symbol (Length _) -> true
        | _ -> false)
    &&
    let half = Int64.shift_left 1L (goal.int_bits - 1) in
    let minimum = Int64.neg half and maximum = Int64.pred half in
    let split = function
      | Term.Constant n ->
          let n = Int64.of_int n in
          if n >= minimum && n <= maximum then Some (Symbol.Zero, n) else None
      | Symbol s -> Some (s, 0L)
      | Sized_array _ -> None
    in
    (* left - right <= bound. Target constants differ by at most 2^63-1. *)
    let relation left right bound =
      match split left, split right with
      | Some (target, l), Some (source, r) ->
          Option.map (fun weight -> source, {destination = target; weight})
            (add (Int64.sub r l) bound)
      | _ -> None
    in
    let hypotheses = List.filter_map (fun {left; right; bound} ->
      if bound = 0L || bound = -1L then relation left right bound else None) goal.facts in
    let range source {destination; weight} =
      (source = Symbol.Zero && weight = maximum)
      || (destination = Symbol.Zero &&
          weight = match source with Symbol.Length _ -> 0L | _ -> half)
    in
    let rec path facts source sum steps target limit =
      match steps with
      | [] -> source = target && sum <= limit
      | edge :: rest ->
          (range source edge || List.mem (source, edge) facts)
          && match add sum edge.weight with
             | None -> false
             | Some sum -> path facts edge.destination sum rest target limit
    in
    (* Only earlier steps may justify an offset. The guard discharges the
       overflow or underflow case before installing either equality edge. *)
    let rec offsets facts = function
      | [] -> Some facts
      | ((Symbol.Offset (base, amount) as offset), steps) :: rest
        when amount >= minimum && amount <= half ->
          let fits =
            if amount >= 0L then
              path facts Zero 0L steps base (Int64.sub maximum amount)
            else
              path facts base 0L steps Zero (Int64.sub amount minimum)
          in
          if not fits then None
          else offsets ((base, {destination = offset; weight = amount}) ::
                        (offset, {destination = base; weight = Int64.neg amount}) ::
                        facts) rest
      | _ -> None
    in
    let proves {offsets = witnesses; path = steps} left right bound =
      match offsets hypotheses witnesses, relation left right bound with
      | Some facts, Some (source, {destination; weight}) ->
          path facts source 0L steps destination weight
      | _ -> false
    in
    proves certificate.lower (Term.Constant 0) goal.index 0L
    && proves certificate.upper goal.index goal.length (Int64.of_int (-goal.width))
end

module Graph : sig
  type t
  val empty : Width.t -> t
  val constrain : t -> left:Term.t -> right:Term.t -> int64 -> t
  val prove : t -> left:Term.t -> right:Term.t -> int64 -> Certificate.proof option
end = struct
  module Nodes = Map.Make (Symbol)

  type t = {
    width : Width.t;
    edges : Certificate.step list Nodes.t;
    witnesses : (Symbol.t * Certificate.step list) list;
    pending : Symbol.t list;
  }

  let empty width = { width; edges = Nodes.singleton Zero []; pending = []; witnesses = [] }

  let insert graph source destination weight =
    let edges = Nodes.update source (fun current ->
      Some ({ Certificate.destination; weight } :: Option.value ~default:[] current)) graph.edges in
    { graph with edges }

  let rec ensure graph symbol =
    if Nodes.mem symbol graph.edges then graph
    else
      let minimum = match symbol with Symbol.Length _ -> 0L | _ -> graph.width.minimum in
      let graph = insert (insert graph Zero symbol graph.width.maximum)
          symbol Zero (Int64.neg minimum) in
      match symbol with
      | Symbol.Offset (base, _) ->
          let graph = ensure graph base in
          { graph with pending = symbol :: graph.pending }
      | _ -> graph

  (* A demand-driven shortest-path query over signed difference bounds.
     Lexical facts can be inconsistent in unreachable branches. Limiting
     paths to the number of vertices keeps negative cycles from looping. *)
  let find_path graph ~source ~target limit =
    if Symbol.compare source target = 0 && limit >= 0L then Some []
    else
      let capacity = Nodes.cardinal graph.edges in
      let queue = Queue.create () in
      let insert_queue pending node weight hops path =
        Queue.add (node, weight, hops, path) queue;
        Nodes.add node weight pending
      in
      let rec search distances =
        match Queue.take_opt queue with
        | None -> None
        | Some (node, weight, hops, path) ->
            if Symbol.compare node target = 0 && weight <= limit then Some (List.rev path)
            else if hops >= capacity || Nodes.find_opt node distances <> Some weight
            then search distances
            else
              let outgoing = Option.value ~default:[] (Nodes.find_opt node graph.edges) in
              let relax distances ({ Certificate.destination; weight = edge } as step) =
                match add_exact weight edge with
                | Some next when Option.fold ~none:true
                    ~some:(fun previous -> next < previous) (Nodes.find_opt destination distances) ->
                    insert_queue distances destination next (hops + 1) (step :: path)
                | _ -> distances
              in
              search (List.fold_left relax distances outgoing)
      in
      search (insert_queue Nodes.empty source 0L 0 [])

  let relation graph ~left ~right limit =
    let target, left = Term.parts left and source, right = Term.parts right in
    let graph = ensure (ensure graph target) source in
    let weight = add_exact limit (Int64.sub right left) in
    graph, source, target, weight

  let constrain graph ~left ~right limit =
    let graph, source, target, weight = relation graph ~left ~right limit in
    Option.fold ~none:graph ~some:(insert graph source target) weight

  let offset_fits graph base amount =
    let open Width in
    if amount >= 0L then
      find_path graph ~source:Zero ~target:base (Int64.sub graph.width.maximum amount)
    else
      find_path graph ~source:base ~target:Zero (Int64.sub amount graph.width.minimum)

  (* An [Offset] is a symbolic wrapping operation until the incoming facts
     prove that its mathematical result fits the target integer range. *)
  let prove_offsets graph =
    let rec pass graph unresolved changed = function
      | [] when changed ->
          let graph = { graph with pending = unresolved } in
          pass graph [] false unresolved
      | [] -> { graph with pending = unresolved }
      | ((Symbol.Offset (base, amount)) as offset) :: rest ->
          (match offset_fits graph base amount with
           | None -> pass graph (offset :: unresolved) changed rest
           | Some path ->
               let graph = insert (insert graph base offset amount)
                   offset base (Int64.neg amount) in
               let witnesses = (offset, path) :: graph.witnesses in
               pass {graph with witnesses} unresolved true rest)
      | offset :: rest -> pass graph (offset :: unresolved) changed rest
    in
    pass graph [] false graph.pending

  let prove graph ~left ~right limit =
    let graph, source, target, weight = relation graph ~left ~right limit in
    Option.bind weight (fun limit ->
      let search graph =
        Option.map (fun path -> {Certificate.offsets = List.rev graph.witnesses; path})
          (find_path graph ~source ~target limit)
      in
      match search graph with
      | None when graph.pending <> [] -> search (prove_offsets graph)
      | result -> result)
end

(* Preserve the source facts separately from the searcher's edge store. *)
type context = { graph : Graph.t; facts : Certificate.fact list }

let constrain context ({Certificate.left; right; bound} as fact) =
  { graph = Graph.constrain context.graph ~left ~right bound;
    facts = fact :: context.facts }

module Binding = struct
  type t = {
    value : Term.t option;
    on_true : Certificate.fact list;
    on_false : Certificate.fact list;
  }
end

let length kind value =
  match kind, value with
  | Length.Array, Term.Sized_array (_, size) -> Some (Term.Constant size)
  | _, value -> Option.map (fun path -> Term.Symbol (Symbol.Length (kind, path))) (Term.path value)

let offset int_bits amount = function
  | Term.Constant n -> Term.Constant (Width.wrap int_bits (Int64.add (Int64.of_int n) amount))
  | Symbol base when amount <> 0L -> Symbol (Offset (base, amount))
  | value -> value

let rec value int_bits bindings = function
  | Lvar id ->
      (match Ident.Map.find_opt id bindings with
       | Some { Binding.value = Some v; _ } -> Some v
       | _ -> Some (Term.Symbol (Symbol.Path (Path.Local id))))
  | Lconst (Const_int n) -> Some (Term.Constant n)
  | Lprim (Pfield (index, _, Immutable), [owner], _) ->
      Option.bind (value int_bits bindings owner) Term.path
      |> Option.map (fun path -> Term.Symbol (Symbol.Path (Path.Field (path, index))))
  | Lprim ((Parraylength _ | Pstringlength | Pbyteslength | Pbigarraydim 1 as op), [arg], _) ->
      let kind = match op with
        | Parraylength _ -> Length.Array | Pbigarraydim _ -> Bigarray | _ -> Bytes in
      Option.bind (value int_bits bindings arg) (length kind)
  | Lprim (Paddint, [arg; Lconst (Const_int n)], _)
  | Lprim (Paddint, [Lconst (Const_int n); arg], _)
  | Lprim (Poffsetint n, [arg], _) ->
      Option.map (offset int_bits (Int64.of_int n)) (value int_bits bindings arg)
  | Lprim (Psubint, [arg; Lconst (Const_int n)], _) ->
      Option.map (offset int_bits (Int64.neg (Int64.of_int n))) (value int_bits bindings arg)
  | _ -> None

let comparison value cmp lhs rhs =
  match value lhs, value rhs with
  | Some lhs, Some rhs ->
      let le left right : Certificate.fact = { left; right; bound = 0L } in
      let lt left right : Certificate.fact = { left; right; bound = -1L } in
      let equal = [le lhs rhs; le rhs lhs] in
      (match cmp with
       | Clt -> [lt lhs rhs], [le rhs lhs]
       | Cle -> [le lhs rhs], [lt rhs lhs]
       | Cgt -> [lt rhs lhs], [le lhs rhs]
       | Cge -> [le rhs lhs], [lt lhs rhs]
       | Ceq -> equal, []
       | Cne -> [], equal)
  | _ -> [], []

let intersection a b = List.filter (fun fact -> List.mem fact b) a

let rec edges int_bits bindings = function
  | Lvar id ->
      (match Ident.Map.find_opt id bindings with
       | Some { Binding.on_true; on_false; _ } -> on_true, on_false
       | None -> [], [])
  | Lprim (Pintcomp cmp, [lhs; rhs], _) -> comparison (value int_bits bindings) cmp lhs rhs
  | Lprim (Pnot, [cond], _) ->
      let yes, no = edges int_bits bindings cond in no, yes
  | Lprim (Psequand, [lhs; rhs], _) ->
      let ly, ln = edges int_bits bindings lhs and ry, rn = edges int_bits bindings rhs in
      ly @ ry, intersection ln (ly @ rn)
  | Lprim (Psequor, [lhs; rhs], _) ->
      let ly, ln = edges int_bits bindings lhs and ry, rn = edges int_bits bindings rhs in
      intersection ly (ln @ ry), ln @ rn
  | _ -> [], []

let remove_redundant_checks ?(int_bits = 63) ?(is_array_initializer = fun _ -> false)
    ?(byte_access = fun _ -> None) ?on_validated code =
  let empty = { graph = Graph.empty (Width.of_bits int_bits); facts = [] } in
  let bind_value bindings id rhs =
    let sized size = Some (Term.Sized_array (Path.Local id, size)) in
    match rhs with
    | Lprim (Pmakearray _, fields, _) -> sized (List.length fields)
    | Lapply { ap_func; ap_args = [count; _]; _ } when is_array_initializer ap_func ->
        (match value int_bits bindings count with
         | Some (Constant n) when n >= 0 -> sized n
         | _ -> None)
    | _ -> value int_bits bindings rhs
  in
  let captured_arrays =
    Ident.Map.filter (fun _ binding ->
      match binding.Binding.value with Some (Sized_array _) -> true | _ -> false)
  in
  let proves_index value {graph; facts} kind width receiver index =
    match Option.bind (value receiver) (length kind), value index with
    | Some length, Some index ->
        let goal : Certificate.goal = { int_bits; facts; index; length; width } in
        (match Graph.prove graph ~left:(Term.Constant 0) ~right:index 0L with
         | None -> false
         | Some lower ->
             match Graph.prove graph ~left:index ~right:length (Int64.of_int (-width)) with
             | None -> false
             | Some upper ->
                 let proof : Certificate.t = { lower; upper } in
                 if not (Certificate.verify goal proof) then false
                 else (Option.iter (fun emit -> emit goal proof) on_validated; true))
    | _ -> false
  in
  let unchecked value graph op receiver index =
    let safe = proves_index value graph in
    match op with
    | Parrayrefs rep when safe Array 1 receiver index -> Parrayrefu rep
    | Parraysets rep when safe Array 1 receiver index -> Parraysetu rep
    | Pstringrefs when safe Bytes 1 receiver index -> Pstringrefu
    | Pbytesrefs when safe Bytes 1 receiver index -> Pbytesrefu
    | Pbytessets when safe Bytes 1 receiver index -> Pbytessetu
    | Pstring_load_16 false when safe Bytes 2 receiver index -> Pstring_load_16 true
    | Pstring_load_32 false when safe Bytes 4 receiver index -> Pstring_load_32 true
    | Pstring_load_64 false when safe Bytes 8 receiver index -> Pstring_load_64 true
    | Pbytes_load_16 false when safe Bytes 2 receiver index -> Pbytes_load_16 true
    | Pbytes_load_32 false when safe Bytes 4 receiver index -> Pbytes_load_32 true
    | Pbytes_load_64 false when safe Bytes 8 receiver index -> Pbytes_load_64 true
    | Pbytes_set_16 false when safe Bytes 2 receiver index -> Pbytes_set_16 true
    | Pbytes_set_32 false when safe Bytes 4 receiver index -> Pbytes_set_32 true
    | Pbytes_set_64 false when safe Bytes 8 receiver index -> Pbytes_set_64 true
    | _ -> op
  in
  let checked_byte_call value graph (call : lambda_apply) =
    match call.ap_func, call.ap_args with
    | Lprim (Pfield _, [(Lprim (Pgetglobal _, [], _) as import)], _),
      receiver :: index :: rest when call.ap_inlined <> Never_inline ->
        let safe width = proves_index value graph Length.Bytes width receiver index in
        let primitive =
          match byte_access call.ap_func, rest with
          | Some (Builtins.Byte_access.Load Word32), [] when safe 4 -> Some (Pbytes_load_32 true)
          | Some (Load Word64), [] when safe 8 -> Some (Pbytes_load_64 true)
          | Some (Store Word32), [_] when safe 4 -> Some (Pbytes_set_32 true)
          | Some (Store Word64), [_] when safe 8 -> Some (Pbytes_set_64 true)
          | _ -> None
        in
        Option.map (fun primitive -> import, primitive) primitive
    | _ -> None
  in
  let rec visit bindings graph = function
    | Llet (mode, kind, id, rhs, body) ->
        let on_true, on_false = edges int_bits bindings rhs in
        let binding : Binding.t = { value = bind_value bindings id rhs; on_true; on_false } in
        Llet (mode, kind, id, visit bindings graph rhs,
              visit (Ident.Map.add id binding bindings) graph body)
    | Lifthenelse (cond, yes, no) ->
        let on_true, on_false = edges int_bits bindings cond in
        Lifthenelse (visit bindings graph cond,
                     visit bindings (List.fold_left constrain graph on_true) yes,
                     visit bindings (List.fold_left constrain graph on_false) no)
    | Lprim ((Psequand | Psequor as op), [lhs; rhs], loc) ->
        let on_true, on_false = edges int_bits bindings lhs in
        let next = match op with Psequand -> on_true | _ -> on_false in
        Lprim (op, [visit bindings graph lhs; visit bindings (List.fold_left constrain graph next) rhs], loc)
    | Lapply call as expr ->
        (match checked_byte_call (value int_bits bindings) graph call with
         | Some (import, primitive) ->
             Lsequence (import, Lprim (primitive, List.map (visit bindings graph) call.ap_args, call.ap_loc))
         | None -> shallow_map (visit bindings graph) expr)
    | Lprim (op, (receiver :: index :: _ as args), loc) ->
        let op = unchecked (value int_bits bindings) graph op receiver index in
        Lprim (op, List.map (visit bindings graph) args, loc)
    | Lfor (id, start, stop, dir, body) ->
        let lower, upper = match dir with Asttypes.Upto -> start, stop | Downto -> stop, start in
        let index = Term.Symbol (Path (Local id)) in
        let graph_in_loop =
          let lower, upper = value int_bits bindings lower, value int_bits bindings upper in
          let graph = Option.fold ~none:graph
            ~some:(fun left -> constrain graph {left; right = index; bound = 0L}) lower in
          Option.fold ~none:graph
            ~some:(fun right -> constrain graph {left = index; right; bound = 0L}) upper
        in
        Lfor (id, visit bindings graph start, visit bindings graph stop, dir,
          visit bindings graph_in_loop body)
    | Lfunction lf -> Lfunction (map_lfunction (visit (captured_arrays bindings) empty) lf)
    | Lletrec (defs, body) ->
        let defs = List.map (fun rb ->
          { rb with def = map_lfunction (visit (captured_arrays bindings) empty) rb.def }) defs in
        Lletrec (defs, visit bindings graph body)
    | expr -> Lambda.shallow_map (visit bindings graph) expr
  in
  if int_bits = 31 || int_bits = 63 then visit Ident.Map.empty empty code else code
