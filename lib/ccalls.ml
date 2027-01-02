(* The external registry: the single source of truth for every C external the
   compiler or its analyses know by name.

   The ARC pass previously assumed every Ccall borrows all arguments,
   returns an owned value, never raises (unless the name was on a hardcoded
   list in [ce_may_raise_fn]) and never yields (unless on another hardcoded
   list in [is_yielding_ccall]); those lists drifted — e.g. [Weak.get_copy]
   was missed once, and [caml_blit_bytes]/[caml_fill_bytes] abort the
   process on out-of-bounds instead of raising [Invalid_argument]. Every
   ABI fact lives here now:

   - [raises]   — the C function stores a caught exception into
                  [ocamlcc_exn_slot]; call sites inside [TryWith] must be
                  wrapped in [CheckExn] so live values unwind.
   - [yields]   — the C function can suspend the current fiber; call sites
                  participate in the shadow-stack protocol.
   - [argc]     — the declared arity of the external; a known symbol called
                  with a different arity is a compile error.

   An entry also records facts other passes need: the libm function behind a
   float primitive, what a call reaches outside the program ([access]) and
   what it does to a descriptor or channel ([handle]). A missing fact means
   the analyses make no claim. [test/externals_test.ml] checks the names and
   arities against the C runtime and the OCaml declarations.

   Unknown non-[caml_] externals can raise or suspend through the runtime
   or an OCaml callback. Their callers use the corresponding cleanup paths. *)

type abi = {
  argc : int;      (* declared arity of the external *)
  raises : bool;   (* stores to [ocamlcc_exn_slot] on failure *)
  yields : bool;   (* can suspend the current fiber *)
}

type lowering = Call of abi | Alias of string | Described
type access = Pure | Clock | Filesystem | Network
type handle = Opens | Borrows | Closes | Checked_fd of int | Checked_pointer of int

type entry = {
  lowering : lowering;
  immediate : bool;
  libm : string option;
  access : access option;
  handle : handle option;
}

(* Float primitives that compute one libm function on unboxed doubles. *)
let libm_functions =
  [ 1, ["sqrt"; "floor"; "ceil"; "exp"; "exp2"; "expm1"; "log"; "log10"; "log2"; "log1p";
        "sin"; "cos"; "tan"; "asin"; "acos"; "atan"; "sinh"; "cosh"; "tanh"; "asinh"; "acosh";
        "atanh"; "cbrt"; "erf"; "erfc"; "trunc"; "round"];
    2, ["fmod"; "copysign"; "pow"; "atan2"; "hypot"; "nextafter"];
    3, ["fma"] ]

let libm_primitive = function
  | "pow" -> "caml_power_float"
  | name -> "caml_" ^ name ^ "_float"

let table =
  let entries = Hashtbl.create 512 in
  let register name entry =
    if Hashtbl.mem entries name then invalid_arg ("Ccalls: duplicate external " ^ name);
    Hashtbl.add entries name entry
  in
  let entry ?(immediate = false) lowering =
    { lowering; immediate; libm = None; access = None; handle = None } in
  let add ?(raises = false) ?(yields = false) ?(immediate = false) argc names =
    List.iter (fun name -> register name (entry ~immediate (Call { argc; raises; yields }))) names
  in
  (* Facts about a name already registered with [add] or [describe]. *)
  let update change names =
    List.iter (fun name -> Hashtbl.replace entries name (change (Hashtbl.find entries name))) names in
  let access kind = update (fun entry -> { entry with access = Some kind }) in
  let handle role = update (fun entry -> { entry with handle = Some role }) in
  let describe = List.iter (fun name -> register name (entry Described)) in

  add 1 ["caml_get_exception_raw_backtrace"; "caml_get_current_callstack"];
  add ~raises:true 1 ["caml_convert_raw_backtrace_slot"];
  add ~raises:true ~immediate:true 2 ["caml_restore_raw_backtrace"];
  add ~immediate:true 1 ["caml_record_backtrace"; "caml_backtrace_status"];

  add 1
    ["ocamlcc_opaque_identity"; "ocamlcc_print_int_val"; "ocamlcc_print_char_val";
     "ocamlcc_print_float_val"; "ocamlcc_print_string_val"; "ocamlcc_print_endline_val";
     "ocamlcc_prerr_string_val"; "ocamlcc_exit_val"; "ocamlcc_fd_close"; "ocamlcc_weak_length";
     "ocamlcc_fiber_create"; "ocamlcc_fiber_sched_get"; "ocamlcc_dls_get"; "caml_continuation_use_noexc";
     "caml_fresh_oo_id"; "caml_set_oo_id"; "caml_alloc_dummy"; "caml_alloc_dummy_float";
     "caml_alloc_dummy_lazy"; "caml_int32_to_float"; "caml_int32_of_float";
     "caml_int32_bits_of_float"; "caml_int32_float_of_bits"; "caml_int64_to_float";
     "caml_int64_of_float"; "caml_int64_bits_of_float"; "caml_int64_float_of_bits";
     "caml_nativeint_to_float"; "caml_nativeint_of_float"; "caml_classify_float"; "caml_sys_exit";
     "ocamlcc_ba_info";
     "ocamlcc_ba_read_bytes"; "caml_atomic_make_contended"; "caml_sys_argv"; "caml_sys_getenv_opt";
     "caml_sys_file_exists"; "caml_sys_time"; "caml_sys_random_seed"; "caml_ml_mutex_new";
     "caml_ml_mutex_try_lock"; "caml_ml_condition_new"; "caml_ml_condition_signal";
     "caml_ml_condition_broadcast"; "caml_ml_thread_self"; "caml_ml_thread_id";
     "caml_ml_thread_yield"; "caml_ml_thread_delay_us"; "caml_ml_thread_set_name";
     "caml_ml_cpu_relax"; "caml_ml_cpu_count"; "caml_signbit_float"; "caml_frexp_float";
     "caml_modf_float"; "caml_lazy_make_block"; "caml_lazy_make_forward";
     "caml_lazy_update_to_forcing"; "caml_lazy_reset_to_lazy"; "caml_lazy_update_to_forward";
     "caml_obj_dup"; "caml_obj_reachable_words"; "caml_gc_counters"; "caml_gc_minor_words";
     "caml_gc_get"; "caml_gc_set"; "caml_memprof_is_sampling"; "caml_memprof_stop";
     "caml_memprof_discard"; "caml_ml_gc_ramp_down"; "caml_gc_tweak_get";
     "caml_gc_tweak_list_active"; "caml_sys_get_stdlib_dirs"; "caml_sys_time_include_children"];
  add 2
    ["caml_update_dummy"; "caml_update_dummy_lazy"; "caml_format_float"; "caml_atomic_load_field";
     "caml_ldexp_float"; "caml_obj_field";
     "caml_obj_with_tag"; "caml_obj_add_offset"; "caml_obj_raw_field"; "caml_gc_tweak_set";
     "caml_get_public_method"; "ocamlcc_self_method"; "caml_get_continuation_callstack"];
  add 3
    ["ocamlcc_bulk_array_sub"; "caml_alloc_stack"; "caml_atomic_exchange_field";
     "caml_atomic_fetch_add_field"; "caml_hexstring_of_float"; "caml_obj_set_field"; "caml_obj_set_raw_field"];
  add 4 ["caml_continuation_use_and_update_handler_noexc"; "caml_atomic_cas_field"];

  add ~raises:true 1
    ["ocamlcc_pipe"; "ocamlcc_weak_create"; "caml_float_of_string"; "ocamlcc_raw_fd_size"; "caml_sys_getenv";
     "caml_sys_is_directory"; "caml_sys_is_regular_file"; "caml_sys_remove"; "caml_sys_chdir";
     "caml_sys_rmdir"; "caml_sys_getcwd"; "caml_sys_read_directory"; "caml_sys_system_command";
     "caml_sys_close"; "caml_ml_mutex_lock"; "caml_ml_mutex_unlock"; "caml_ml_thread_spawn";
     "caml_ml_thread_join"; "caml_ml_thread_join_value"; "caml_ephe_create"; "caml_ephe_get_data";
     "caml_ephe_get_data_copy"; "caml_ephe_unset_data"; "caml_ephe_check_data"; "caml_gc_stat";
     "caml_gc_quick_stat"; "caml_ml_gc_ramp_up"];
  add ~raises:true 2
    ["caml_install_signal_handler"; "ocamlcc_weak_get"; "ocamlcc_weak_get_copy"; "ocamlcc_weak_check"; "caml_sys_rename";
     "caml_sys_mkdir"; "caml_ml_condition_wait"; "caml_ba_get_generic"; "caml_ba_get_1";
     "caml_ba_change_layout"; "caml_ba_slice"; "caml_ba_blit"; "caml_ba_fill"; "caml_ba_reshape";
     "caml_obj_block"; "caml_floatarray_get"; "caml_ephe_get_key"; "caml_ephe_get_key_copy";
     "caml_ephe_unset_key"; "caml_ephe_check_key"; "caml_ephe_set_data"; "caml_ephe_blit_data";
     "ocamlcc_public_method"];
  add ~raises:true 3
    ["ocamlcc_weak_set"; "caml_sys_open"; "ocamlcc_raw_fd_lseek"; "caml_ba_create"; "caml_ba_get_2";
     "caml_ba_sub"; "caml_floatarray_set"; "caml_ephe_set_key"; "caml_memprof_start"];
  add ~raises:true 4
    ["ocamlcc_fd_read"; "ocamlcc_fd_write"; "ocamlcc_ba_of_bytes"; "caml_ba_get_3";
     "ocamlcc_bigstring_get"];
  add ~raises:true 5 ["caml_ephe_blit_key"; "caml_weak_blit"];

  add ~raises:true ~yields:true 1 ["ocamlcc_fiber_suspend"; "ocamlcc_effect_perform"];
  add ~raises:true ~yields:true 2 ["ocamlcc_fiber_resume"];
  add ~raises:true ~yields:true 3 ["ocamlcc_effect_runstack"; "ocamlcc_effect_reperform"];
  add ~raises:true ~yields:true 4 ["ocamlcc_effect_resume"];

  add ~immediate:true 0 ["ocamlcc_finalizers_due"];
  add ~immediate:true 1
    ["ocamlcc_arc_is_shared"; "ocamlcc_arc_collect_slice"; "ocamlcc_arc_sched_slice";
     "caml_sys_convert_signal_number"; "caml_sys_rev_convert_signal_number";
     "ocamlcc_fiber_is_done"; "ocamlcc_fiber_is_main"; "ocamlcc_fiber_sched_set"; "ocamlcc_dls_set";
     "ocamlcc_monotonic_ns"; "ocamlcc_set_at_exit_fn"; "ocamlcc_caml_install_lookup";
     "ocamlcc_lexing_install_engine"; "ocamlcc_raw_fd_isatty"; "ocamlcc_stdio_flush";
     "ocamlcc_ptr_id"; "ocamlcc_has_threads"; "ocamlcc_marshal_kind"; "caml_obj_tag"; "ocamlcc_sys_is_win32";
     "caml_get_minor_free"; "caml_final_release"; "caml_zstd_initialize"];
  add ~immediate:true 2
    ["ocamlcc_bulk_equal_bytes"; "ocamlcc_bulk_compare_bytes";
     "ocamlcc_effect_register_exceptions"; "ocamlcc_pin_path"; "ocamlcc_poller_wait"; "ocamlcc_zstd_compress_bytes"];
  add ~immediate:true 3 ["ocamlcc_poller_unwatch_waiter"];
  add ~immediate:true 4
    ["ocamlcc_bulk_fill_bytes"; "ocamlcc_bulk_array_fill"; "caml_hash";
     "ocamlcc_zstd_decompress_bytes"];
  add ~immediate:true 5 ["ocamlcc_bulk_blit_bytes"; "ocamlcc_bulk_array_blit"];

  add ~raises:true ~immediate:true 0 ["ocamlcc_poll_finalizers"];
  add ~raises:true ~immediate:true 1
    ["ocamlcc_fiber_can_yield"; "ocamlcc_raw_fd_close"; "caml_ba_num_dims"; "caml_ba_kind";
     "caml_ba_layout"; "caml_gc_minor"; "caml_gc_major_slice"; "caml_terminfo_rows"];
  add ~raises:true ~immediate:true 2
    ["caml_equal"; "caml_notequal"; "caml_compare"; "caml_lessthan"; "caml_lessequal";
     "caml_greaterthan"; "caml_greaterequal"; "caml_ba_dim"; "caml_final_register";
     "caml_final_register_called_without_value"];
  add ~raises:true ~immediate:true 3
    ["ocamlcc_poller_watch"; "caml_ba_set_generic"; "caml_ba_set_1"];
  add ~raises:true ~immediate:true 4
    ["ocamlcc_poller_wait_adding"; "ocamlcc_raw_fd_read"; "ocamlcc_raw_fd_write"; "caml_ba_set_2"];
  add ~raises:true ~immediate:true 5
    ["ocamlcc_ba_to_bytes"; "ocamlcc_ba_of_bytes_slice"; "caml_ba_set_3"; "ocamlcc_bigstring_set"];

  add ~raises:true ~yields:true ~immediate:true 1
    ["caml_gc_major"; "caml_gc_full_major"; "caml_gc_compaction"];
  add ~raises:true ~yields:true ~immediate:true 3 ["caml_lex_engine"; "caml_new_lex_engine"];

  List.iter (fun (argc, functions) ->
    List.iter (fun libm ->
      let call = Call { argc; raises = false; yields = false } in
      register (libm_primitive libm) { (entry call) with libm = Some libm; access = Some Pure })
      functions) libm_functions;

  (* The compiler specializes polymorphic comparison to these names. *)
  List.iter (fun comparison ->
    List.iter (fun kind ->
      register (Printf.sprintf "caml_%s_%s" kind comparison)
        { (entry (Alias ("caml_" ^ comparison))) with access = Some Pure })
      ["string"; "bytes"])
    ["equal"; "notequal"; "compare"; "lessthan"; "lessequal"; "greaterthan"; "greaterequal"];

  (* No runtime call has these names. [Anf] expands two of them, the ARC
     stdlib replaces the other [caml_] ones, and the Unix port binds its own
     stubs through the native ABI. The analyses still meet them in source. *)
  describe
    ["caml_create_bytes"; "caml_array_make"; "caml_blit_bytes"; "caml_blit_string"; "caml_fill_bytes";
     "caml_array_concat"; "caml_array_sub"; "caml_array_blit"; "caml_format_int";
     "caml_int_of_string"; "caml_int32_format"; "caml_int32_of_string"; "caml_int64_format";
     "caml_int64_of_string"; "caml_nativeint_of_string"; "caml_ml_open_descriptor_in";
     "caml_ml_open_descriptor_out"; "caml_ml_close_channel"; "caml_ml_input_char"; "caml_ml_input";
     "caml_ml_output"; "caml_ml_output_char"; "caml_ml_flush"];
  let unix_filesystem =
    ["arc_unix_access"; "arc_unix_chdir"; "arc_unix_chmod"; "arc_unix_closedir"; "arc_unix_fchmod";
     "arc_unix_fstat"; "arc_unix_fsync"; "arc_unix_ftruncate"; "arc_unix_getcwd"; "arc_unix_link";
     "arc_unix_link_follow"; "arc_unix_lockf"; "arc_unix_lseek"; "arc_unix_mkdir";
     "arc_unix_opendir"; "arc_unix_openfile"; "arc_unix_readdir"; "arc_unix_readlink";
     "arc_unix_realpath"; "arc_unix_rename"; "arc_unix_rewinddir"; "arc_unix_rmdir";
     "arc_unix_stat"; "arc_unix_symlink"; "arc_unix_truncate"; "arc_unix_unlink"; "arc_unix_utimes"]
  and unix_clock = ["arc_unix_gettimeofday"; "arc_unix_localtime"; "arc_unix_mktime"]
  and unix_network =
    ["arc_unix_accept"; "arc_unix_bind"; "arc_unix_connect"; "arc_unix_gethostname";
     "arc_unix_listen"; "arc_unix_setsockopt_bool"; "arc_unix_setsockopt_int";
     "arc_unix_setsockopt_timeout"; "arc_unix_shutdown"; "arc_unix_socket";
     "arc_unix_socket_name"; "arc_unix_socketpair"]
  in
  let h2_borrows =
    ["arc_h2_step"; "arc_h2_submit"; "arc_h2_consume"; "arc_h2_chunk"; "arc_h2_borrow";
     "arc_h2_finish"; "arc_h2_trailers"; "arc_h2_reset"; "arc_h2_goaway"] in
  List.iter describe
    [h2_borrows; ["arc_h2_create"; "arc_h2_destroy"]; unix_filesystem; unix_clock; unix_network;
     ["arc_unix_read"; "arc_unix_write"; "arc_unix_close"; "arc_unix_set_cloexec"; "arc_unix_set_nonblock";
      "arc_unix_isatty"; "arc_unix_tcgetattr"; "arc_unix_tcsetattr"; "arc_unix_tcflush"]];

  access Filesystem unix_filesystem;
  access Filesystem
    ["caml_sys_file_exists"; "caml_sys_is_directory"; "caml_sys_is_regular_file"; "caml_sys_open";
     "caml_sys_close"; "caml_sys_remove"; "caml_sys_rename"; "caml_sys_chdir"; "caml_sys_mkdir";
     "caml_sys_rmdir"; "caml_sys_getcwd"; "caml_sys_read_directory"; "caml_ml_open_descriptor_in";
     "caml_ml_open_descriptor_out"; "caml_ml_close_channel"];
  access Clock unix_clock;
  access Clock ["caml_sys_time"; "caml_sys_time_include_children"];
  access Network unix_network;
  access Pure
    ["caml_equal"; "caml_notequal"; "caml_compare"; "caml_lessthan"; "caml_lessequal";
     "caml_greaterthan"; "caml_greaterequal"; "caml_hash"; "caml_create_bytes"; "caml_array_make";
     "caml_blit_bytes"; "caml_blit_string"; "caml_fill_bytes"; "caml_array_concat"; "caml_array_sub";
     "caml_array_blit"; "caml_format_int"; "caml_format_float"; "caml_int_of_string";
     "caml_float_of_string"; "caml_int32_format"; "caml_int32_of_string"; "caml_int64_format";
     "caml_int64_of_string"; "caml_nativeint_of_string"; "caml_obj_tag"; "caml_obj_dup";
     "caml_obj_field"; "caml_obj_set_field"; "caml_classify_float"; "caml_fresh_oo_id"];

  (* [arc_unix_openfile] and [arc_unix_socket] return a negative error
     or a descriptor. Track ownership through the typed sign test. *)
  handle (Checked_fd 3) ["arc_unix_openfile"];
  handle (Checked_fd 4) ["arc_unix_socket"];
  handle (Checked_pointer 5) ["arc_h2_create"];
  handle Closes ["arc_h2_destroy"];
  handle Borrows h2_borrows;
  handle Opens ["caml_ml_open_descriptor_in"; "caml_ml_open_descriptor_out"];
  handle Borrows
    ["arc_unix_read"; "arc_unix_write"; "arc_unix_set_cloexec"; "arc_unix_set_nonblock";
     "arc_unix_fstat"; "arc_unix_fchmod"; "arc_unix_lseek"; "arc_unix_ftruncate"; "arc_unix_fsync";
     "arc_unix_lockf"; "arc_unix_bind"; "arc_unix_connect"; "arc_unix_listen";
     "arc_unix_socket_name"; "arc_unix_shutdown";
     "arc_unix_setsockopt_bool"; "arc_unix_setsockopt_int"; "arc_unix_setsockopt_timeout";
     "arc_unix_isatty"; "arc_unix_tcgetattr"; "arc_unix_tcsetattr"; "arc_unix_tcflush";
     "caml_ml_input_char"; "caml_ml_input"; "caml_ml_output";
     "caml_ml_output_char"; "caml_ml_flush"];
  handle Closes ["arc_unix_close"; "caml_ml_close_channel"];
  entries

let fact select name = Option.bind (Hashtbl.find_opt table name) select

let find_opt = fact (function { lowering = Call abi; _ } -> Some abi | _ -> None)

let find name =
  match find_opt name with
  | Some abi -> abi
  | None -> { argc = 0; raises = true; yields = true }

let is_known name = Option.is_some (find_opt name)

let canonical name =
  match Hashtbl.find_opt table name with
  | Some { lowering = Alias target; _ } -> target
  | Some _ | None -> name

let returns_imm name =
  match Hashtbl.find_opt table name with
  | Some { immediate; _ } -> immediate
  | None -> false

let libm name argc =
  match Hashtbl.find_opt table name with
  | Some { lowering = Call abi; libm; _ } when abi.argc = argc -> libm
  | Some _ | None -> None

let access = fact (fun entry -> entry.access)
let handle = fact (fun entry -> entry.handle)

let entries () =
  Hashtbl.fold (fun name { lowering; _ } acc -> (name, lowering) :: acc) table []
  |> List.sort compare
