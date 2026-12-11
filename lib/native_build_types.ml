module Link = struct
  type mode = Static | Executable | Shared of string list option

  module Request = struct
    type t = {
      mode : mode;
      target : Target.t;
      toolchain : Target.Toolchain.t;
      work_dir : string;
      output : string;
      user_objects : string list;
      internal_objects : string list;
      extra_ldflags : string list;
      verbose : bool;
    }
  end
end

module Runtime = struct
  type t = {
    target : Target.t;
    single_thread : bool;
    prefer_prebuilt : bool;
    include_main : bool;
    prebuilt_dir : string option;
    source_dir : string option;
    work_dir : string;
    toolchain : Target.Toolchain.t;
    verbose : bool;
  }
end

module Xcframework_slice = struct
  type t = { library : string; headers : string option }
end
