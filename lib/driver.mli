include module type of struct include Driver_config end

val resolve_target : string -> (target_spec, string) result
(** Resolve a CLI [--target] name (["host"], QBE targets ["arm64_apple"],
    ["arm64"], ["amd64_sysv"], ["rv64"], ["amd64_apple"], ["amd64_win"], or
    platform targets ["ios-arm64"], ["ios-sim-arm64"], ["ios-xcframework"],
    ["android-arm64"], ["android-x86_64"], ["linux-arm64"], ["linux-amd64"],
    ["linux-rv64"], ["macos-arm64"], ["macos-amd64"]). *)

val plan_build_order : string list -> (build_step list, string) result
(** Parse [.mli]/[.ml] module dependencies with compiler-libs [Depend] and
    return the topologically sorted build steps. *)

val build : config -> (string, string) result
(** Execute the full single-binary driver pipeline and return the output path. *)
