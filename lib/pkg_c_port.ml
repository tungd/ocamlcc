open Sys_util
open Result_syntax
open Ocpkg_format

type t = { cflags : string list; ldflags : string list }

let sysroot_environment root triple =
  let directories = ["usr/lib/" ^ triple ^ "/pkgconfig"; "usr/lib/pkgconfig"; "usr/share/pkgconfig"] in
  let scoped = ["PKG_CONFIG_PATH", "";
                "PKG_CONFIG_LIBDIR", String.concat ":" (List.map (Filename.concat root) directories);
                "PKG_CONFIG_SYSROOT_DIR", root] in
  let inherited = Unix.environment () |> Array.to_list |> List.filter (fun entry ->
    not (List.exists (fun (name, _) -> String.starts_with ~prefix:(name ^ "=") entry) scoped)) in
  List.map (fun (name, value) -> name ^ "=" ^ value) scoped @ inherited |> Array.of_list

let resolve ?sysroot ~target ~package (port : C_port.t) =
  match port.pkg_config with
  | [] -> Ok {cflags = port.cflags; ldflags = port.ldflags}
  | requirements ->
      let tool = Sys.getenv_opt "PKG_CONFIG" in
      let env = Option.bind sysroot (fun root -> Option.map (sysroot_environment root) (Target.linux_triple target)) in
      let configured value = Option.exists (fun value -> value <> "") value in
      let context = package ^ " pkg-config for " ^ target.Target.name in
      if not (Target.is_host target || Option.is_some env || configured tool
              || configured (Sys.getenv_opt "PKG_CONFIG_LIBDIR")) then
        Error (context ^ " requires --sysroot, a target PKG_CONFIG or PKG_CONFIG_LIBDIR")
      else
        let prog = Option.value ~default:"pkg-config" tool in
        let specs = List.map (fun spec -> String.concat " " (C_port.Requirement.fields spec)) requirements in
        let query flag =
          with_temp_dir "ocpkg-pkg-config-" (fun temp ->
            let output = Filename.concat temp "flags" in
            let* () = run_cmd ~verbose:false ~stdout_file:output ?env prog (flag :: specs)
              |> Result.map_error (fun msg ->
                Printf.sprintf "%s (%s): %s" context (String.concat ", " specs) msg) in
            match Ppx.parse_command ("pkg-config " ^ read_file output) with
            | Ok command -> Ok command.args
            | Error _ -> Error (context ^ ": invalid shell quoting in " ^ flag ^ " output"))
        in
        let* cflags = query "--cflags" in
        let+ ldflags = query "--libs" in
        {cflags = port.cflags @ cflags; ldflags = port.ldflags @ ldflags}

let include_flags ~root (port : C_port.t) =
  List.map (fun path -> "-I" ^ Rel_path.resolve ~root path) port.include_dirs
