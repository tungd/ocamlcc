open Sys_util
open Result_syntax
open Ocpkg_format

type t = { cflags : string list; ldflags : string list }

let resolve ~target ~package (port : C_port.t) =
  match port.pkg_config with
  | [] -> Ok {cflags = port.cflags; ldflags = port.ldflags}
  | requirements ->
      let tool = Sys.getenv_opt "PKG_CONFIG" in
      let configured value = Option.exists (fun value -> value <> "") value in
      let context = package ^ " pkg-config for " ^ target.Target.name in
      if not (Target.is_host target || configured tool || configured (Sys.getenv_opt "PKG_CONFIG_LIBDIR")) then
        Error (context ^ " requires a target PKG_CONFIG or PKG_CONFIG_LIBDIR")
      else
        let prog = Option.value ~default:"pkg-config" tool in
        let specs = List.map (fun spec -> String.concat " " (C_port.Requirement.fields spec)) requirements in
        let query flag =
          with_temp_dir "ocpkg-pkg-config-" (fun temp ->
            let output = Filename.concat temp "flags" in
            let* () = run_cmd ~verbose:false ~stdout_file:output prog (flag :: specs)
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
