module Toolchain = struct
  type t = {
    target : Target.t;
    sysroot : string option;
    commands : Target.Toolchain.t;
    qbe : string;
    stdlib : string;
    fingerprint : Sha256.t;
    single_thread : bool;
    mode : Build_mode.t;
    debug_info : bool;
    cflags : string list;
    verbose : bool;
    cache : string;
    index : Digest_index.t;
    pool : Pkg_parallel.Pool.t;
    progress : Pkg_progress.t;
  }
end

module Workspace = struct
  module Product = struct
    type t = Native of { target : string; kind : Ocpkg_format.kind option } | Xcframework
  end

  type options = {
    product : Product.t;
    output : string option;
    sysroot : string option;
    depfile : string option;
    test_name : string option;
    extra_ldflags : string list;
    single_thread : bool;
    verbose : bool;
    verify_cache : bool;
    contracts : bool;
    emit_header : string option;
    jobs : int;
    progress : bool;
    mode : Build_mode.t;
    debug_info : bool option;
  }
end

module Project = struct
  type t = { root : string; manifest : Ocpkg_format.manifest }
  type path_package = {
    path_pkg_name : Ocpkg_format.Package_name.t;
    path_root : string;
    path_manifest : Ocpkg_format.manifest;
  }
end

module Compile = struct
  type scope = {
    visible : string list;
    hidden : string list;
    archives : string list;
    package_keys : Sha256.t list;
  }

  module Rewriter = struct
    type t = { executable : string; digest : Sha256.t; args : string list }

    let cache_fields t =
      ("ppx_driver", Sha256.to_hex t.digest) :: List.map (fun arg -> "ppx_arg", arg) t.args
  end

  type output = {
    objects : string list;
    units : string list;
    compiled : int;
    hits : int;
    parsed : Ppx.Prepared.t;
  }

  type event =
    | Start of int * string
    | Finish of int * string * bool
end
