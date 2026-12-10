module Request = struct
  type export_policy = Omit | Collect | Seal

  type t = {
    filename : string;
    modname : string;
    include_dirs : string list;
    hidden_include_dirs : string list;
    stdlib_dir : string option;
    output_prefix : string option;
    emit_cmi : bool;
    nopervasives : bool;
    nostdlib : bool;
    no_alias_deps : bool;
    nolabels : bool;
    open_modules : string list;
    emit_entry : bool;
    inline_single_thread_rc : bool;
    target : Target.t;
    mode : Build_mode.t;
    debug_info : bool;
    imports : string -> Anf.exports option;
    summaries : Export_summary.Loader.t option;
    export_policy : export_policy;
  }

  let create ~filename ~modname =
    { filename; modname; include_dirs = []; hidden_include_dirs = []; stdlib_dir = None;
      output_prefix = None; emit_cmi = false; nopervasives = false;
      nostdlib = false; no_alias_deps = false; nolabels = false;
      open_modules = []; emit_entry = true; inline_single_thread_rc = false;
      target = Target.detect_host_target (); mode = Build_mode.Release; debug_info = false;
      imports = (fun _ -> None); summaries = None; export_policy = Omit }
end

module Output = struct
  type 'ssa artifact = {
    ssa : 'ssa;
    interface : string option;
    exports : Anf.exports;
  }

  type t = string artifact
end

module Destination = struct
  type t = File of string | Stdout
end
