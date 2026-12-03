module Output = struct
  type generated = {
    header : string;  (** Public declarations in the generated C header. *)
    shim_c : string;  (** C implementation of the ABI wrappers. *)
    exported_symbols : string list;
  }
end

module Field = struct
  type 'a t = { rf_name : string; rf_type : 'a }

  let tuple types = List.mapi (fun i rf_type -> { rf_name = Printf.sprintf "f%d" i; rf_type }) types
end

let translate ?ast ~include_dirs ~nopervasives ~nostdlib ~filename source emit =
  match Frontend.with_typed_interface ?ast ~include_dirs ~nopervasives ~nostdlib
          ~filename source (fun sg env -> try emit sg env with Failure msg -> Error msg) with
  | Error { msg } -> Error msg
  | Ok result -> result

let from_file ~ast ~filename generate =
  match (if Option.is_some ast then "" else Sys_util.read_file filename) with
  | exception Sys_error msg -> Error msg
  | source -> generate source
