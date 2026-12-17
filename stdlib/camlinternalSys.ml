(**************************************************************************)
(*                                                                        *)
(*   Pure OCaml Callback named-value registry, Backtrace slots, and Sys   *)
(*   configuration / warnings helpers (--nopervasives).                   *)
(*                                                                        *)
(**************************************************************************)

include CamlinternalPrimitives

external cast : 'a -> 'b = "%identity"

type obj_t

external set_at_exit_fn : obj_t -> unit = "ocamlcc_set_at_exit_fn"
external sys_is_win32 : unit -> bool = "ocamlcc_sys_is_win32"
external sys_argv : unit -> string array = "caml_sys_argv"
external sys_getenv_opt : string -> string option = "caml_sys_getenv_opt"

type 'a mref = { mutable contents : 'a }

(* ---- Callback named-value table ---- *)

let named_lock = Mutex.create ()
let named_table : (string * obj_t) list mref = { contents = [] }

let rec replace_binding k v acc = function
  | [] -> (k, v) :: acc
  | (k0, v0) :: rest ->
      if k0 = k then rev_append acc ((k, v) :: rest)
      else replace_binding k v ((k0, v0) :: acc) rest

let register_named_value (name : string) (v : 'a) =
  let ov : obj_t = cast v in
  Mutex.protect named_lock (fun () ->
    named_table.contents <- replace_binding name ov [] named_table.contents);
  if name = "Pervasives.do_at_exit" then set_at_exit_fn ov

let lookup_named_value (name : string) : 'a option =
  let rec find = function
    | [] -> None
    | (k, v) :: rest -> if k = name then Some (cast v) else find rest
  in
  Mutex.protect named_lock (fun () -> find named_table.contents)

external install_named_value_lookup : (string -> obj_t option) -> unit =
  "ocamlcc_caml_install_lookup"

let () = install_named_value_lookup lookup_named_value

(* ---- Backtraces ---- *)

external record_backtrace : bool -> unit = "caml_record_backtrace"
external backtrace_status : unit -> bool = "caml_backtrace_status"
external get_exception_raw_backtrace : unit -> 'a = "caml_get_exception_raw_backtrace"
external convert_raw_backtrace_slot : 'a -> 'b = "caml_convert_raw_backtrace_slot"

external get_current_callstack : int -> 'a = "caml_get_current_callstack"
let ml_debug_info_status () = 0

let raw_backtrace_slot bt i =
  if i < 0 || i >= array_length bt then raise (Invalid_argument "index out of bounds");
  cast (array_unsafe_get bt i)

let raw_backtrace_next_slot (_slot : 'a) : 'a option = None

let convert_raw_backtrace bt =
  let length = array_length bt in
  let slots = array_make length (cast 0) in
  for i = 0 to length - 1 do
    array_unsafe_set slots i (convert_raw_backtrace_slot (array_unsafe_get bt i))
  done;
  slots

(* ---- Sys configuration & warnings ---- *)

let warnings_enabled : bool mref = { contents = false }

let get_config () =
  ((if sys_is_win32 () then "Win32" else "Unix"), 64, false)

let get_executable_name () =
  let argv = sys_argv () in
  if array_length argv > 0 then array_get argv 0 else ""

let get_proc_self_exe () : string option = None
let io_buffer_size () = 65536
let runtime_variant () = ""
let runtime_parameters () = ""
external convert_signal_number : int -> int = "caml_sys_convert_signal_number"
external rev_convert_signal_number : int -> int = "caml_sys_rev_convert_signal_number"
let enable_runtime_warnings (b : bool) = warnings_enabled.contents <- b
let runtime_warnings_enabled () = warnings_enabled.contents

let temp_dir_name () =
  match sys_getenv_opt "TMPDIR" with
  | Some t -> if t <> "" then t else "/tmp"
  | None -> "/tmp"
