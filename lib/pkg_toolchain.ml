open Sys_util
open Result_syntax

include Pkg_build_types.Toolchain

let self () = realpath_or_self (executable_path ())

let compiler_binary () =
  let executable = self () in
  let sibling = Filename.concat (Filename.dirname executable) in
  let names = if Filename.basename executable = "ocpkg_main.exe" then ["occ"; "main.exe"] else ["occ"] in
  match List.find_opt Sys.file_exists (List.map sibling names) with
  | Some _ as compiler -> compiler
  | None -> find_in_path "occ"

let require what = function Some file -> Ok file | None -> Error ("cannot locate " ^ what)

let compile_c tools ~flags input output =
  let mode_flags = Build_mode.cflags ~debug_info:tools.debug_info tools.mode in
  let flags = Target.pic_flags tools.target @ mode_flags @ tools.cflags @ flags in
  Linker.compile_source ~verbose:tools.verbose tools.commands flags input output

let assemble tools ssa output =
  let asm = Filename.remove_extension output ^ ".s" in
  let* () = Linker.emit_assembly ~verbose:tools.verbose ~qbe:(Some tools.qbe) tools.target ~ssa ~asm in
  let+ () = compile_c tools ~flags:[] asm output in
  Sys.remove asm

let archive tools = Linker.update_archive ~verbose:tools.verbose tools.commands

let copy_into directory source =
  let target = Filename.concat directory (Filename.basename source) in
  write_file target (read_file source)

let parallel_run ~pool ~held ~progress ~prefix ~summary_label tasks =
  let total = List.length tasks in
  let scope = Pkg_progress.start_scope progress ~prefix ~total in
  let names = Array.of_list (List.map fst tasks) in
  let fns = List.map (fun (_, f) -> fun _report -> f ()) tasks in
  let started = Unix.gettimeofday () in
  let res =
    Pkg_parallel.map ~pool ~held
      ~on_start:(fun i -> Pkg_progress.task_started scope ~id:i ~name:names.(i))
      ~on_done:(fun i _ -> Pkg_progress.task_finished ~id:i ~cached:false scope)
      fns
  in
  let elapsed = Pkg_progress.format_duration (Unix.gettimeofday () -. started) in
  let summary =
    match res with
    | Ok _ -> Some (Printf.sprintf "Built %s (%d units, %s)" summary_label total elapsed)
    | Error _ -> None
  in
  Pkg_progress.end_scope ?summary scope;
  res

let pack_stdlib ~pool ~held ~progress ~index ~cache ~stdlib_source ~fingerprint ~mode ~debug_info ~qbe ~target ~commands ~verbose =
  let store = Filename.concat cache "stdlib" in
  let+ entry =
    Build_cache.ensure ~hasher:(Digest_index.hasher index) ~store ~key:fingerprint (fun destination ->
      with_temp_dir (Printf.sprintf "occ-stdlib-%d-" (Unix.getpid ())) (fun work ->
        let started = Unix.gettimeofday () in
        let compile_scope = ref None in
        let prev_idx = ref (-1) in
        let on_step idx total name =
          let s = match !compile_scope with
            | Some s -> s
            | None ->
                let s = Pkg_progress.start_scope progress ~prefix:"stdlib" ~total in
                compile_scope := Some s;
                s
          in
          if !prev_idx >= 0 then Pkg_progress.task_finished ~id:!prev_idx ~cached:false s;
          prev_idx := idx - 1;
          Pkg_progress.task_started s ~id:(idx - 1) ~name
        in
        let on_compiled () =
          Option.iter (fun s ->
            if !prev_idx >= 0 then Pkg_progress.task_finished ~id:!prev_idx ~cached:false s;
            Pkg_progress.end_scope s) !compile_scope
        in
        let+ () =
          Stdlib_build.build_archive ~on_step ~on_compiled
            ~parallel:(parallel_run ~pool ~held ~progress ~prefix:"stdlib-asm" ~summary_label:"standard library")
            ~mode ~debug_info ~verbose ~qbe ~target ~toolchain:commands
            ~directory:(Filename.concat work "stdlib") ~destination stdlib_source
        in
        let elapsed = Pkg_progress.format_duration (Unix.gettimeofday () -. started) in
        Pkg_progress.milestone progress (Printf.sprintf "Prepared standard library (%s)" elapsed))) in
  entry.directory

module Stdlib_input = struct
  type t = Prebuilt of string | Source of string

  let files = function
    | Prebuilt directory -> files_with_extensions directory [".cmi"; ".a"; ".a.opt"; ".o"; ".exports"]
    | Source path -> [path]
end

let prepare ~index ~cache ~target:name ~single_thread ~cflags ~verbose
    ?(mode = Build_mode.Release) ?debug_info ?pool ?(held = false) ?progress () =
  let debug_info = Build_mode.debug_info mode debug_info in
  let pool = match pool with Some p -> p | None -> Pkg_parallel.Pool.create 1 in
  let progress = match progress with Some p -> p | None -> Pkg_progress.create ~enabled:false ~verbose in
  let* target = Target.resolve name in
  let* qbe = Target.qbe None in
  let* commands = Target.toolchain target in
  let* compiler = compiler_binary () |> require "occ" in
  let host = Target.is_host target in
  let allow_prebuilt = host && mode = Build_mode.Release && not debug_info in
  let* stdlib_input =
    match Target.prebuilt_stdlib None with
    | Some dir when allow_prebuilt && Sys.file_exists (Filename.concat dir "stdlib.cmi")
                        && Option.is_some (Export_summary.find_archive dir) ->
        Ok (Stdlib_input.Prebuilt dir)
    | _ ->
        let+ source = Target.stdlib_sources None |> require "standard library sources" in
        Stdlib_input.Source source
  in
  let rt_sources = Option.fold ~none:[] ~some:(fun dir ->
        files_with_extensions dir [".c"; ".h"; ".inc"; ".S"]
        @ files_with_extensions (Filename.concat dir "caml") [".h"]) (Target.runtime_sources None) in
  let rt_objects =
    if allow_prebuilt then
      Option.fold ~none:[] ~some:(fun dir -> files_with_extensions dir [".a"; ".o"])
        (Target.prebuilt_runtime ~single_thread None)
    else []
  in
  let hasher = Digest_index.hasher index in
  let* digests = Build_cache.fingerprints ~hasher
      (compiler :: self () :: qbe :: Stdlib_input.files stdlib_input @ rt_sources @ rt_objects) in
  let options =
    ["schema", "1"; "target", target.name; "qbe-target", target.qbe_target;
     "rc", string_of_bool single_thread; "mode", Build_mode.to_string mode;
     "debug-info", string_of_bool debug_info;
     "cc", commands.cc_prog; "ar", commands.ar_prog]
    @ List.map (fun flag -> "cc-base", flag) commands.cc_base_args
    @ List.map (fun flag -> "cflag", flag) cflags
  in
  let fingerprint = Build_cache.key (options @ digests) in
  let* stdlib, fingerprint = match stdlib_input with
    | Prebuilt directory -> Ok (directory, fingerprint)
    | Source stdlib_source ->
        let* stdlib =
          pack_stdlib ~pool ~held ~progress ~index ~cache ~stdlib_source ~fingerprint ~mode ~debug_info ~qbe ~target ~commands ~verbose in
        let+ artifacts = Build_cache.fingerprints ~hasher (files_with_extensions stdlib [".cmi"; ".a"; ".a.opt"]) in
        stdlib, Build_cache.key (("source toolchain", Sha256.to_hex fingerprint) :: artifacts)
  in
  Ok {target; commands; qbe; stdlib; fingerprint; single_thread; mode; debug_info; cflags; verbose; cache; index; pool; progress}

let runtime ?(held = false) tools ~include_main =
  let key = Build_cache.key
      ["toolchain", Sha256.to_hex tools.fingerprint; "main", string_of_bool include_main] in
  let store = Filename.concat tools.cache "runtime" in
  let+ entry = Build_cache.ensure ~hasher:(Digest_index.hasher tools.index) ~store ~key (fun directory ->
    with_temp_dir (Printf.sprintf "occ-runtime-%d-" (Unix.getpid ())) (fun work ->
      let* inputs = Runtime_build.link_inputs
          ~parallel:(parallel_run ~pool:tools.pool ~held ~progress:tools.progress ~prefix:"runtime" ~summary_label:"runtime")
          ~mode:tools.mode ~debug_info:tools.debug_info ~extra_cflags:tools.cflags
          { single_thread = tools.single_thread; prefer_prebuilt = Target.is_host tools.target;
            include_main; prebuilt_dir = None; source_dir = None; work_dir = work;
            toolchain = tools.commands; verbose = tools.verbose } in
      List.iter (copy_into directory) inputs;
      Ok ())) in
  files_with_extensions entry.directory [".a"; ".o"]

let stdlib_link_inputs tools ~archive =
  match (if archive then Export_summary.find_archive tools.stdlib else None) with
  | Some library -> [library]
  | None -> files_with_extensions tools.stdlib [".o"]
