open Ocpkg_format
open Sys_util.Result_syntax

let usage = {|Usage: ocpkg <command>

  init [name]             Create ocpkg.mod and a starter executable
  add|get name[@version] ...  Pin and vendor packages from the snapshot
  remove name ...         Remove direct dependencies and unused vendor trees
  upgrade [name ...]      Adopt catalog recipes for selected dependencies
  clean [--global]       Clear workspace or shared cache artifacts
  disk [--json]           Report workspace and shared cache disk usage
  prune [options]         Safely remove old or corrupt cache entries
  version                 Show the tool version
  vendor [--offline]      Freeze and verify the workspace vendor tree
  tidy                    Canonicalize requirements and update the lock
  verify                  Verify the lock and vendor tree
  query [name]            List selected packages or show a locked recipe
  check [--json] [--verification warn|error|off]  Typecheck without linking
  api|doc SYMBOL          Show the public signature or documentation
  definition|references SYMBOL   Locate a definition or its uses
  context SYMBOL          Show signature, documentation, definition and references
  holes [FILE]            Show expected types and candidates for [%hole]
  prove [Module.function] [--target native|embedded] [--export DIR] [--timeout-ms N] [--json]
  diff REV [--target native|embedded]  Compare APIs, contracts, proofs, effects and callers
  impact SYMBOL|FILE      List callers and affected tests
                          All semantic queries accept --json
  merlin                  Generate editor configuration for the locked workspace
  build [options]         Compile and link the workspace offline
        [-j N|--jobs N] [--no-progress] [--debug|--release] [-g]
        [--target TARGET] [--sysroot DIR] [--shared|--static|--exe|--xcframework]
        [--test NAME] [--contracts] [--ldflag FLAG] [--emit-header FILE] [--verify-cache]
        [--verification warn|error|off] [--depfile PATH] [-o PATH]
  publish [names...]      Publish package artifacts for external consumers
        [--debug|--release] [--target TARGET] [--sysroot DIR] --into DIR
  run [options] [-- args] Build and run the executable
  test [options] [names] [-- args]  Run configured tests
  env                     Show workspace, cache and toolchain paths
|}

let display_package recipe =
  Printf.printf "%s %s\n" (Package_name.to_string recipe.package.name) recipe.package.version

let clean directory names =
  try List.iter (fun name -> Sys_util.rm_rf (Filename.concat directory name)) names; Ok ()
  with
  | Sys_error message -> Error message
  | Unix.Unix_error (error, _, path) -> Error (path ^ ": " ^ Unix.error_message error)

let print_verified count = Printf.printf "Verified %d vendored packages\n" count

let add workspace specs =
  let+ selected = Pkg_project.add ~fetch:Http_fetch.download workspace specs in
  List.iter (fun (item : requirement) ->
    Printf.printf "%s %s\n" (Package_name.to_string item.name) item.version) selected

let vendor workspace ~offline =
  let+ count = Pkg_project.vendor ~fetch:Http_fetch.download ~offline workspace in
  print_verified count

let verify workspace =
  let* lock = Pkg_project.read_lock workspace in
  let+ () = Pkg_vendor.verify ~vendor:(Pkg_project.vendor_dir workspace) lock.packages in
  print_verified (List.length lock.packages)

let query workspace = function
  | None ->
      let+ lock = Pkg_project.read_lock workspace in
      List.iter display_package lock.packages;
      List.iter (fun (entry : path_lock) ->
        Printf.printf "%s path (%s)\n" (Package_name.to_string entry.path_name) entry.directory)
        lock.path_packages
  | Some key ->
      let* name = Package_name.of_string key in
      let* lock = Pkg_project.read_lock workspace in
      match List.find_opt (fun recipe -> recipe.package.name = name) lock.packages with
      | Some recipe -> print_string (print_snapshot [recipe]); Ok ()
      | None ->
          match List.find_opt (fun (entry : path_lock) -> entry.path_name = name) lock.path_packages with
          | Some entry -> Printf.printf "%s path => %s\n" key entry.directory; Ok ()
          | None -> Error ("missing package: " ^ key)

let env () =
  let* cache = Pkg_project.cache_dir () in
  let show name = function Some value -> Printf.printf "%s=%s\n" name value | None -> () in
  (match Pkg_project.open_workspace () with
   | Ok workspace -> show "OCPKG_ROOT" (Some workspace.root)
   | Error _ -> ());
  show "OCPKG_CACHE" (Some cache);
  show "OCPKG_SNAPSHOT" (Pkg_project.root_catalog ());
  show "OCC" (Pkg_toolchain.compiler_binary ());
  show "QBE" (Result.to_option (Target.qbe None));
  show "OCC_Z3" (Proof_solver.executable ());
  show "OCC_STDLIB" (Target.prebuilt_stdlib None);
  show "OCC_RUNTIME" (Target.prebuilt_runtime None);
  Ok ()

let with_project command =
  let* workspace = Pkg_project.open_workspace () in
  command workspace

let with_dependencies command =
  with_project (fun workspace -> Pkg_project.with_dependencies workspace command)

let split_args args =
  let rec split prefix = function
    | [] -> List.rev prefix, []
    | "--" :: rest -> List.rev prefix, rest
    | arg :: rest -> split (arg :: prefix) rest
  in
  split [] args

let build_options args =
  let product target mode =
    let native kind =
      let target = Option.value ~default:"host" target in
      Ok (Workspace.Product.Native {target; kind}) in
    match target, mode with
    | (None | Some "ios-xcframework"), Some `Xcframework
    | Some "ios-xcframework", None -> Ok Workspace.Product.Xcframework
    | Some "ios-xcframework", Some (`Native _) -> Error "conflicting output modes"
    | Some _, Some `Xcframework -> Error "--xcframework selects its own targets"
    | _, None -> native None
    | _, Some (`Native kind) -> native (Some kind)
  in
  let parse_jobs raw =
    match int_of_string_opt raw with
    | Some n when n >= 1 -> Ok n
    | _ -> Error ("invalid job count: " ^ raw)
  in
  let rec parse (options : Workspace.options) target mode positional = function
    | [] ->
        let+ product = product target mode in
        {options with product}, List.rev positional
    | "--target" :: name :: rest -> parse options (Some name) mode positional rest
    | "--sysroot" :: dir :: rest -> parse {options with sysroot = Some dir} target mode positional rest
    | "--sysroot" :: [] -> Error "missing sysroot directory"
    | ("-o" | "--into") :: path :: rest -> parse {options with output = Some path} target mode positional rest
    | "--test" :: name :: rest -> parse {options with test_name = Some name} target mode positional rest
    | "--test" :: [] -> Error "missing test name"
    | "--depfile" :: path :: rest -> parse {options with depfile = Some path} target mode positional rest
    | "--depfile" :: [] -> Error "missing depfile path"
    | "--ldflag" :: flag :: rest -> parse {options with extra_ldflags = options.extra_ldflags @ [flag]} target mode positional rest
    | "--ldflag" :: [] -> Error "missing linker flag"
    | ("-j" | "--jobs") :: raw :: rest ->
        let* jobs = parse_jobs raw in
        parse {options with jobs} target mode positional rest
    | flag :: rest when String.starts_with ~prefix:"--jobs=" flag ->
        parse options target mode positional ("--jobs" :: String.sub flag 7 (String.length flag - 7) :: rest)
    | flag :: rest when String.starts_with ~prefix:"-j" flag && String.length flag > 2 ->
        parse options target mode positional ("--jobs" :: String.sub flag 2 (String.length flag - 2) :: rest)
    | ("-j" | "--jobs") :: [] -> Error "missing job count"
    | "--no-progress" :: rest -> parse {options with progress = false} target mode positional rest
    | ("--debug" | "-O0") :: rest -> parse {options with mode = Build_mode.Debug} target mode positional rest
    | ("--release" | "-O2") :: rest -> parse {options with mode = Build_mode.Release} target mode positional rest
    | "-g" :: rest -> parse {options with debug_info = Some true} target mode positional rest
    | "-g0" :: rest -> parse {options with debug_info = Some false} target mode positional rest
    | ("--exe" | "--shared" | "--static" | "--xcframework" as flag) :: rest ->
        let selected =
          match flag with
          | "--exe" -> `Native Exe
          | "--shared" -> `Native Shared
          | "--static" -> `Native Static
          | _ -> `Xcframework
        in
        if mode <> None && mode <> Some selected then Error "conflicting output modes"
        else parse options target (Some selected) positional rest
    | "--emit-header" :: path :: rest ->
        parse {options with emit_header = Some path} target mode positional rest
    | "--verification" :: value :: rest ->
        let* verification = Proof_diagnostics.Mode.parse value in
        parse {options with verification} target mode positional rest
    | "--contracts" :: rest -> parse {options with contracts = true} target mode positional rest
    | "--verify-cache" :: rest -> parse {options with verify_cache = true} target mode positional rest
    | ("-v" | "--verbose") :: rest -> parse {options with verbose = true} target mode positional rest
    | flag :: _ when String.starts_with ~prefix:"-" flag -> Error ("unknown build option: " ^ flag)
    | arg :: rest -> parse options target mode (arg :: positional) rest
  in
  parse Workspace.defaults None None [] args

let run = function
  | [] | ["-h"] | ["--help"] -> print_string usage; Ok ()
  | ["env"] -> env ()
  | "init" :: (([] | [_]) as names) ->
      let+ _ = Pkg_project.initialize ~name:(List.nth_opt names 0) in
      print_endline "Created ocpkg.mod"
  | ("add" | "get") :: (_ :: _ as specs) ->
      with_project (fun workspace -> add workspace specs)
  | "remove" :: (_ :: _ as specs) ->
      with_project (fun workspace -> Pkg_project.remove workspace specs)
  | "upgrade" :: specs ->
      with_project (fun workspace -> Pkg_project.upgrade ~fetch:Http_fetch.download workspace specs)
  | ["clean"] -> with_project (fun workspace -> clean (Filename.concat workspace.root ".ocpkg") ["bin"; "cache"])
  | ["clean"; "--global"] ->
      let* cache = Pkg_project.cache_dir () in
      clean cache ["pkg"; "path-unit"; "unit"; "proof"; "summary"; "contracts"; "ppx"; "ppx-entry"; "ppx-ast"; "stdlib"; "runtime"; "stat-index"; "archives"; "occ-unit"; "occ-obj"; "occ-c"]
  | (["disk"] | ["disk"; "--json"]) as args ->
      let+ output = Pkg_disk.run ~json:(List.mem "--json" args) () in
      print_string output;
      if not (String.ends_with ~suffix:"\n" output) then print_newline ()
  | "prune" :: args ->
      let+ output = Pkg_prune.run args in
      print_string output;
      if not (String.ends_with ~suffix:"\n" output) then print_newline ()
  | ["version"] | ["--version"] -> print_endline ("ocpkg " ^ Ocpkg_version.value); Ok ()
  | ["vendor"] -> with_project (fun workspace -> vendor workspace ~offline:false)
  | ["vendor"; "--offline"] -> with_project (fun workspace -> vendor workspace ~offline:true)
  | ["tidy"] -> with_project Pkg_project.tidy
  | ["verify"] -> with_dependencies verify
  | ["query"] -> with_dependencies (fun workspace -> query workspace None)
  | ["query"; key] -> with_dependencies (fun workspace -> query workspace (Some key))
  | "check" :: args ->
      let json, rest = List.partition (String.equal "--json") args in
      Diagnostics.run ~json:(json <> []) (fun () ->
        let* verification = match rest with
          | [] -> Ok Proof_diagnostics.Mode.Warn
          | ["--verification"; value] -> Proof_diagnostics.Mode.parse value
          | _ -> Error "expected check [--json] [--verification warn|error|off]"
        in
        with_project (fun workspace -> Workspace.inspect workspace ~verification ()))
  | ("api" | "doc" | "context" | "definition" | "references" | "impact" | "diff" | "holes" as command) :: args ->
      let json, args = List.partition (String.equal "--json") args in
      let compact, targets = List.partition (String.equal "--compact") args in
      let* target, bits = match targets with
        | [] when command = "holes" -> Ok ("", None)
        | [symbol] -> Ok (symbol, None)
        | [rev; "--target"; ("native" | "embedded" as name)]
        | ["--target"; ("native" | "embedded" as name); rev] when command = "diff" ->
            Ok (rev, Some (if name = "native" then 63 else 31))
        | _ -> Error ("invalid arguments to " ^ command) in
      with_project (fun workspace ->
        let+ output = Project_query.run workspace ?bits ~compact:(compact <> []) ~json:(json <> []) command target in
        print_endline output)
  | "prove" :: args -> with_project (fun workspace -> Verification.run workspace args)
  | ["merlin"] -> with_project Workspace.merlin
  | "build" :: flags ->
      let* options, positional = build_options flags in
      if positional <> [] then Error "build expects options"
      else with_project (fun workspace ->
        let+ output = Workspace.build workspace options in print_endline output)
  | "publish" :: flags ->
      let* options, names = build_options flags in
      (match options.output with
       | None -> Error "publish requires --into DIR"
       | Some into ->
           with_project (fun workspace ->
             let+ directories = Workspace.publish workspace options ~into ~names in
             List.iter print_endline directories))
  | "run" :: flags ->
      let flags, forwarded = split_args flags in
      let* options, args = build_options flags in
      with_project (fun workspace -> Workspace.run workspace options (args @ forwarded))
  | "test" :: flags ->
      let flags, args = split_args flags in
      let* options, names = build_options flags in
      with_project (fun workspace -> Workspace.test workspace options names args)
  | _ -> Error ("invalid arguments\n" ^ usage)

let () =
  let result = run (List.tl (Array.to_list Sys.argv)) in
  Compile_profile.mark "<ocpkg>" "finished";
  match result with
  | Ok () -> ()
  | Error message -> prerr_endline ("ocpkg: " ^ message); exit 1
