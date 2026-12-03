open Qbe_types

module Labels = Map.Make (String)
module Label_set = Set.Make (String)

module Graph = struct
  type t = { blocks : block Labels.t; order : string list; added : string list }

  let of_blocks blocks =
    let by_label = List.fold_left (fun map b -> Labels.add b.label b map) Labels.empty blocks in
    { blocks = by_label; order = List.map (fun b -> b.label) blocks; added = [] }

  let find graph label = Labels.find label graph.blocks
  let put graph block = { graph with blocks = Labels.add block.label block graph.blocks }
  let add graph block = { (put graph block) with added = block.label :: graph.added }
  let to_blocks graph = List.map (find graph) (graph.order @ List.rev graph.added)
end

module Incoming = struct
  type t = Shared of Qbe_types.t | Select of (string * Qbe_types.t) list

  let of_edges = function
    | [] -> None
    | (_, first) :: _ as edges ->
        Some (if List.for_all (fun (_, value) -> value = first) edges then Shared first else Select edges)
end

module Merge = struct
  let phi_plans graph labels term =
    match term with
    | Jmp target ->
        let block = Graph.find graph target in
        let count = Label_set.cardinal labels in
        let plan = function
          | Phi (ty, dst, args) ->
              let merge, other = List.partition (fun (label, _) -> Label_set.mem label labels) args in
              if List.length merge <> count then None
              else
                Option.map (fun values -> Either.Left (ty, dst, other, values))
                  (Incoming.of_edges merge)
          | inst -> Some (Either.Right inst)
        in
        let plans = List.filter_map plan block.insts in
        if List.length plans <> List.length block.insts then None
        else Some (Some (target, plans))
    | Ret _ | Hlt | Tail_call _ -> Some None
    | Br _ -> None

  let remove_tail length block =
    List.take (List.length block.insts - length) block.insts

  let install ~fresh_label ~fresh_temp graph ~members ~term ~length ~setup ~body =
    let labels = Label_set.of_list members in
    let open Sys_util.Option_syntax in
    let* successor = phi_plans graph labels term in
    let join_cost = Option.fold ~none:0 ~some:(fun (_, phis) ->
      List.fold_left (fun count -> function
        | Either.Left (_, _, _, Incoming.Select _) -> count + 1
        | _ -> count) 0 phis) successor in
    let saved = (List.length members - 1) * length - 1 in
    if saved <= setup + join_cost then None
    else
      let label = fresh_label "tail" in
      let insts, graph = Option.fold ~none:([], graph)
        ~some:(fun (target, plans) ->
          let phis, rewritten = List.fold_left_map (fun phis -> function
            | Either.Right inst -> phis, inst
            | Either.Left (ty, dst, other, values) ->
                let phis, value = match values with
                  | Incoming.Shared value -> phis, value
                  | Incoming.Select args ->
                      let v = fresh_temp "tail_arg" in
                      Phi (ty, v, args) :: phis, v
                in
                phis, Phi (ty, dst, (label, value) :: other)) [] plans in
          List.rev phis, Graph.put graph { (Graph.find graph target) with insts = rewritten })
        successor in
      let graph = List.fold_left (fun graph predecessor ->
        let block = Graph.find graph predecessor in
        Graph.put graph { block with insts = remove_tail length block; term = Jmp label })
        graph members in
      Some (Graph.add graph { label; insts = insts @ body ~fresh_temp; term })
end

module Temperature = struct
  let loop_blocks graph =
    let visit_successors label visit =
      match (Graph.find graph label).term with
      | Jmp dst -> visit dst
      | Br (_, first, second) -> visit first; visit second
      | Ret _ | Tail_call _ | Hlt -> ()
    in
    let blocks = graph.Graph.order @ List.rev graph.added in
    List.fold_left (fun loops -> function
      | [] -> loops
      | [label] ->
          let self = ref false in
          visit_successors label (fun dst -> if dst = label then self := true);
          if !self then Label_set.add label loops else loops
      | group -> List.fold_left (fun loops label -> Label_set.add label loops) loops group)
      Label_set.empty (Digraph.strongly_connected_components ~iter_successors:visit_successors blocks)

  let cold label =
    List.exists (fun prefix -> String.starts_with ~prefix label)
      ["exn_err."; "exn_check."; "bnd_oob."; "sbnd_oob."; "div_zero.";
       "bdiv_zero."; "finalizers_check."; "finalizers_run."; "rc_release_slow."]

  let allows_merge loops left right =
    (cold left && cold right)
    || (not (cold left || cold right)
        && not (Label_set.mem left (Lazy.force loops) || Label_set.mem right (Lazy.force loops)))
end

module Exact = struct
  module Buckets = Map.Make (struct
    type t = bool * term * inst * inst
    let compare = Stdlib.compare
  end)

  let is_tail_instruction = function Call_void _ | Store _ -> true | _ -> false

  let rec suffix = function
    | inst :: rest when is_tail_instruction inst -> inst :: suffix rest
    | _ -> []

  let rec common lhs rhs = match lhs, rhs with
    | a :: lhs, b :: rhs when a = b -> a :: common lhs rhs
    | _ -> []

  let buckets blocks =
    List.fold_left (fun buckets block ->
      match block.term, suffix (List.rev block.insts) with
      | (Jmp _ | Ret _ | Hlt | Tail_call _ as term), (first :: second :: _ as tail) ->
          Buckets.update (Temperature.cold block.label, term, first, second)
            (fun entries -> Some ((block.label, tail) :: Option.value ~default:[] entries)) buckets
      | _ -> buckets) Buckets.empty blocks

  let run ~fresh_label ~fresh_temp graph blocks =
    let loops = lazy (Temperature.loop_blocks graph) in
    Buckets.fold (fun (cold, term, _, _) group graph ->
      let group = match group with
        | _ :: _ :: _ when not cold ->
            List.filter (fun (label, _) -> not (Label_set.mem label (Lazy.force loops))) group
        | _ -> group in
      match group with
      | (_, first) :: (_ :: _ as others) ->
          let tail = List.fold_left (fun tail (_, next) -> common tail next) first others in
          let members = List.rev_map fst group in
          let body ~fresh_temp:_ = List.rev tail in
          Option.value ~default:graph
            (Merge.install ~fresh_label ~fresh_temp graph ~members ~term
               ~length:(List.length tail) ~setup:0 ~body)
      | _ -> graph)
      (buckets blocks) graph
end

module Parameterized = struct
  module Operand = struct
    type difference = ty * Qbe_types.t * Qbe_types.t
    type t = Same of ty * Qbe_types.t | Choose of difference

    let varying = function Temp _ | Int _ -> true | _ -> false
  end

  module Call = struct
    type t = { fn : Qbe_types.t; operands : Operand.t list }

    let align differences (lhs : Qbe_types.call) (rhs : Qbe_types.call) =
      let open Sys_util.Option_syntax in
      let rec arguments differences args1 args2 acc =
        match args1, args2 with
        | [], [] -> Some (differences, { fn = lhs.fn; operands = List.rev acc })
        | (ty, a) :: xs, (ty', b) :: ys when ty = ty' ->
            if a = b then arguments differences xs ys (Operand.Same (ty, a) :: acc)
            else if Operand.varying a && Operand.varying b then
              let key = ty, a, b in
              let* differences =
                if List.mem key differences then Some differences
                else if List.length differences = 2 then None
                else Some (key :: differences)
              in
              arguments differences xs ys (Operand.Choose key :: acc)
            else None
        | _ -> None
      in
      match lhs.fn with
      | Global _ | Extern _ when lhs.fn = rhs.fn ->
          arguments differences lhs.args rhs.args []
      | _ -> None

    let emit operands { fn; operands = args } =
      let args = List.map (function
        | Operand.Same (ty, value) -> ty, value
        | Choose ((ty, _, _) as key) -> ty, List.assoc key operands) args in
      Call_void { fn; args }
  end

  let common_suffix lhs rhs =
    let rec align differences calls lhs rhs =
      match lhs, rhs with
      | Call_void l :: lhs, Call_void r :: rhs ->
          (match Call.align differences l r with
           | Some (differences, call) -> align differences (call :: calls) lhs rhs
           | None -> differences, calls)
      | _ -> differences, calls
    in
    align [] [] (List.rev lhs) (List.rev rhs)

  let run ~fresh_label ~fresh_temp graph =
    let loops = lazy (Temperature.loop_blocks graph) in
    let merge graph a b =
      let left, right = Graph.find graph a, Graph.find graph b in
      let differences, calls =
        if a <> b && left.term = right.term then common_suffix left.insts right.insts
        else [], [] in
      let setup, length = List.length differences, List.length calls in
      if setup = 0 || length <= setup + 1 || not (Temperature.allows_merge loops a b)
      then graph
      else
        let body ~fresh_temp =
          let phis, operands = List.split (List.rev_map (fun ((ty, l, r) as key) ->
            let v = fresh_temp "tail_arg" in
            Phi (ty, v, [a, l; b, r]), (key, v)) differences) in
          phis @ List.map (Call.emit operands) calls
        in
        Option.value ~default:graph
          (Merge.install ~fresh_label ~fresh_temp graph ~members:[a; b]
             ~term:left.term ~length ~setup ~body)
    in
    List.fold_left (fun graph label ->
      match (Graph.find graph label).term with
      | Br (_, left, right) -> merge graph left right
      | _ -> graph) graph graph.Graph.order
end

let run ~fresh_label ~fresh_temp blocks =
  (* A shared machine-code tail cannot retain two distinct source locations. *)
  if List.exists (fun b -> List.exists (function Dbgloc _ -> true | _ -> false) b.insts) blocks
  then blocks
  else
    let graph = Graph.of_blocks blocks in
    let graph = Parameterized.run ~fresh_label ~fresh_temp graph in
    Graph.to_blocks (Exact.run ~fresh_label ~fresh_temp graph (Graph.to_blocks graph))
