type vertex = {
  index : int;
  mutable lowlink : int;
  mutable on_stack : bool;
}

let strongly_connected_components ~iter_successors nodes =
  let vertices = Hashtbl.create 16 in
  let stack = Stack.create () in
  let components = ref [] in
  let rec visit node =
    let index = Hashtbl.length vertices in
    let vertex = { index; lowlink = index; on_stack = true } in
    Hashtbl.add vertices node vertex;
    Stack.push (node, vertex) stack;
    iter_successors node (fun child ->
      match Hashtbl.find_opt vertices child with
      | None ->
          let child = visit child in
          vertex.lowlink <- min vertex.lowlink child.lowlink
      | Some child when child.on_stack ->
          vertex.lowlink <- min vertex.lowlink child.index
      | Some _ -> ());
    if vertex.lowlink = index then begin
      let rec pop component =
        let member, info = Stack.pop stack in
        info.on_stack <- false;
        let component = member :: component in
        if info.index = index then component else pop component
      in
      components := pop [] :: !components
    end;
    vertex
  in
  List.iter (fun node -> if not (Hashtbl.mem vertices node) then ignore (visit node)) nodes;
  List.rev !components

type 'a visit = Pending | Visiting | Visited of 'a

module Reachability (Nodes : Set.S) = struct
  let collect ~expand roots =
    let rec visit seen = function
      | [] -> seen
      | node :: rest when Nodes.mem node seen -> visit seen rest
      | node :: rest -> visit (Nodes.add node seen) (expand node rest)
    in
    visit Nodes.empty roots
end

module Ready = struct
  type 'a t = {
    compare : 'a -> 'a -> int;
    degrees : ('a, int) Hashtbl.t;
    dependents : ('a, 'a) Hashtbl.t;
    mutable ready : 'a list;
  }

  let create ~compare ~dependencies vertices =
    let degrees = Hashtbl.create (List.length vertices) in
    let dependents = Hashtbl.create (List.length vertices) in
    List.iter (fun vertex -> Hashtbl.add degrees vertex 0) vertices;
    let ready = List.filter (fun vertex ->
      let degree = List.fold_left (fun count dependency ->
        if Hashtbl.mem degrees dependency then begin
          Hashtbl.add dependents dependency vertex;
          count + 1
        end else count) 0 (dependencies vertex) in
      Hashtbl.replace degrees vertex degree;
      degree = 0) vertices in
    { compare; degrees; dependents; ready = List.sort compare ready }

  let is_empty t = t.ready = []

  let take t =
    match t.ready with
    | [] -> None
    | vertex :: rest -> t.ready <- rest; Some vertex

  let complete t vertex =
    let unlocked = List.filter (fun dependent ->
      let degree = Hashtbl.find t.degrees dependent - 1 in
      Hashtbl.replace t.degrees dependent degree;
      degree = 0) (Hashtbl.find_all t.dependents vertex) in
    t.ready <- List.merge t.compare t.ready (List.sort t.compare unlocked)
end

let dependency_order ?(active = []) ~key ~resolve roots =
  let open Result.Syntax in
  let states = Hashtbl.create 16 in
  List.iter (fun node -> Hashtbl.add states node Visiting) active;
  let ordered = ref [] in
  let rec visit edge =
    let node = key edge in
    let state = Option.value ~default:Pending (Hashtbl.find_opt states node) in
    let* resolved = resolve state edge in
    match resolved with
    | None -> Ok ()
    | Some (value, children) ->
        Hashtbl.replace states node Visiting;
        let+ () = Sys_util.Result_list.iter visit children in
        Hashtbl.replace states node (Visited value);
        ordered := value :: !ordered
  in
  let+ () = Sys_util.Result_list.iter visit roots in
  List.rev !ordered
