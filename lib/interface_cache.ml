open Sys_util.Result_syntax

module Seen = Set.Make (String)

let fingerprint ?(hasher = Build_cache.default_hasher) label path =
  let+ digest = hasher.file path in
  label, Sha256.to_hex digest

let find_in ~dirs ~filenames =
  List.find_map (fun dir ->
    List.find_map (fun filename ->
      let path = Filename.concat dir filename in
      if Sys.file_exists path then Some path else None) filenames) dirs

let optional_file ?(hasher = Build_cache.default_hasher) fields ~name ~prefix suffix =
  let path = prefix ^ suffix in
  if Sys.file_exists path then
    let+ field = fingerprint ~hasher (name ^ suffix) path in
    field :: fields
  else Ok fields

let fingerprints ?(hasher = Build_cache.default_hasher) ~parsed ~resolve_name ~find ~sidecars ~imports (step : Dep_graph.Step.t) =
  let* references = Dep_graph.references ~parsed step in
  let rec visit seen fields = function
    | [] -> Ok (List.sort compare fields)
    | name :: rest ->
        let name = resolve_name name in
        if Seen.mem name seen then visit seen fields rest
        else
          let seen = Seen.add name seen in
          match find name with
          | None -> visit seen fields rest
          | Some path ->
              let* file = fingerprint ~hasher (name ^ ".cmi") path in
              let* fields = sidecars (file :: fields) ~name ~prefix:(Filename.remove_extension path) in
              visit seen fields (imports ~name path @ rest)
  in
  visit Seen.empty [] (step.modname :: references)
