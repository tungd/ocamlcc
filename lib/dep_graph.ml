module Step = struct
  type t = {
    modname : string;
    kind : [ `Mli | `Ml ];
    path : string;
  }
end

let parse_deps ~parsed ~(kind : [ `Mli | `Ml ]) path =
  let open Result.Syntax in
  let add parse prepared visit =
    let* ast = prepared parsed path in
    let ast = match ast with
      | Some ast -> ast
      | None -> Frontend.parse_file parse ~filename:path path
    in
    visit Depend.String.Map.empty ast;
    Ok ()
  in
  try
    let saved = !Depend.free_structure_names in
    Fun.protect
      ~finally:(fun () -> Depend.free_structure_names := saved)
      (fun () ->
        Depend.free_structure_names := Depend.String.Set.empty;
        let* () = match kind with
          | `Mli -> add Parse.interface Ppx.Prepared.interface Depend.add_signature
          | `Ml -> add Parse.implementation Ppx.Prepared.implementation Depend.add_implementation
        in
        Ok (Depend.String.Set.elements !Depend.free_structure_names))
  with exn ->
    Error (Printf.sprintf "dependency parse failed for %s:\n%s" path (Frontend.error_msg exn))

module Plan = struct
  type group = {
    steps : Step.t list;
    deps : int list;
  }
end

module Modules = Map.Make (String)

type sources = { intf : int option; impl : int option }

let index_sources files =
  let rec collect index modules steps = function
    | [] -> Ok (Array.of_list (List.rev steps), modules)
    | path :: remaining ->
        let modname = Pipeline.module_name_of_file path in
        let sources = Modules.find_opt modname modules
                      |> Option.value ~default:{ intf = None; impl = None } in
        let continue kind sources =
          collect (index + 1) (Modules.add modname sources modules)
            ({ Step.modname; kind; path } :: steps) remaining
        in
        if Filename.check_suffix path ".mli" then
          if Option.is_some sources.intf then Error ("duplicate .mli for module " ^ modname)
          else continue `Mli { sources with intf = Some index }
        else if Filename.check_suffix path ".ml" then
          if Option.is_some sources.impl then Error ("duplicate .ml for module " ^ modname)
          else continue `Ml { sources with impl = Some index }
        else Error ("expected .ml or .mli input: " ^ path)
  in
  collect 0 Modules.empty [] files

let source_dependencies ~parsed steps modules =
  let open Result.Syntax in
  let hard = Array.make (Array.length steps) [] in
  let all = Array.make (Array.length steps) [] in
  let rec discover index =
    if index = Array.length steps then Ok (hard, all)
    else
      let { Step.modname; kind; path } = steps.(index) in
      let* references = parse_deps ~parsed ~kind path in
      let depend ?(required = true) target =
        Option.iter (fun target ->
          all.(index) <- target :: all.(index);
          if required then hard.(index) <- target :: hard.(index)) target
      in
      if kind = `Ml then depend (Modules.find modname modules).intf;
      List.iter (fun name ->
        if name <> modname then
          match Modules.find_opt name modules with
          | None -> ()
          | Some { intf = None; impl } -> depend impl
          | Some { intf; impl } ->
              depend intf;
              if kind = `Ml then depend ~required:false impl) references;
      discover (index + 1)
  in
  discover 0

(* Kahn order with a deterministic source-order tie break. Dependencies
   outside the supplied vertex set have already been scheduled. *)
let topological_order ~compare ~dependencies vertices =
  let ready = Digraph.Ready.create ~compare ~dependencies vertices in
  let rec visit order =
    match Digraph.Ready.take ready with
    | None -> if List.length order = List.length vertices then Some (List.rev order) else None
    | Some vertex -> Digraph.Ready.complete ready vertex; visit (vertex :: order)
  in
  visit []

let plan_build_dag ?(parsed = Ppx.Prepared.empty) ocaml_files =
  let open Result.Syntax in
  let* steps, modules = index_sources ocaml_files in
  let* hard, all = source_dependencies ~parsed steps modules in
  let count = Array.length steps in
  let components =
    Digraph.strongly_connected_components (List.init count Fun.id)
      ~iter_successors:(fun index visit -> List.iter visit all.(index))
    |> List.map (List.sort Int.compare) |> Array.of_list
  in
  let group_of = Array.make count 0 in
  Array.iteri (fun group -> List.iter (fun index -> group_of.(index) <- group)) components;
  let dependencies = Array.mapi (fun group members ->
    List.concat_map (fun index -> all.(index)) members
    |> List.filter_map (fun index ->
         let dependency = group_of.(index) in
         if dependency = group then None else Some dependency)
    |> List.sort_uniq Int.compare) components
  in
  let compare_groups left right =
    Int.compare (List.hd components.(left)) (List.hd components.(right))
  in
  let cyclic = Error "cyclic module dependency detected" in
  match topological_order ~compare:compare_groups ~dependencies:(Array.get dependencies)
          (List.init (Array.length components) Fun.id) with
  | None -> cyclic
  | Some ordered ->
      let positions = Array.make (Array.length components) 0 in
      List.iteri (fun position group -> positions.(group) <- position) ordered;
      Sys_util.Result_list.map (fun group ->
        match topological_order ~compare:Int.compare ~dependencies:(Array.get hard) components.(group) with
        | None -> cyclic
        | Some indices ->
            let steps = List.map (Array.get steps) indices in
            let deps = List.map (Array.get positions) dependencies.(group) |> List.sort Int.compare in
            Ok { Plan.steps; deps }) ordered

let plan_build_order ?parsed ocaml_files =
  Result.map (List.concat_map (fun (g : Plan.group) -> g.steps)) (plan_build_dag ?parsed ocaml_files)

let references ?(parsed = Ppx.Prepared.empty) (step : Step.t) =
  parse_deps ~parsed ~kind:step.kind step.path
