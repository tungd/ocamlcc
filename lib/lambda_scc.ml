open Lambda

let dependencies definitions =
  List.fold_left (fun deps rb -> Ident.Map.add rb.id (free_variables (Lfunction rb.def)) deps)
    Ident.Map.empty definitions

let components definitions deps =
  let vertices = List.map (fun rb -> rb.id) definitions in
  let by_id = List.mapi (fun i rb -> rb.id, (i, rb)) definitions
    |> Ident.Map.of_list in
  let iter_successors id visit =
    Ident.Set.iter (fun dep -> if Ident.Map.mem dep by_id then visit dep) (Ident.Map.find id deps)
  in
  Digraph.strongly_connected_components ~iter_successors vertices
  |> List.map (fun ids ->
    List.map (fun id -> Ident.Map.find id by_id) ids
    |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
    |> List.map snd)
