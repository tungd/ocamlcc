(* C-call ABI registry: the single source of truth for every C external the
   compiler lowers to [Anf.Ccall].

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

   Unknown non-[caml_] externals can raise or suspend through the runtime
   or an OCaml callback. Their callers use the corresponding cleanup paths. *)

type abi = {
  argc : int;      (* declared arity of the external *)
  raises : bool;   (* stores to [ocamlcc_exn_slot] on failure *)
  yields : bool;   (* can suspend the current fiber *)
}

type entry = External of { abi : abi; immediate : bool } | Immediate_builtin

let table =
  let entries = Hashtbl.create 256 in
  let add ?(raises = false) ?(yields = false) ?(immediate = false) argc names =
    let entry = External { abi = { argc; raises; yields }; immediate } in
    List.iter (fun name -> Hashtbl.add entries name entry) names
  in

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
     "caml_nativeint_to_float"; "caml_nativeint_of_float"; "caml_sqrt_float"; "caml_floor_float";
     "caml_ceil_float"; "caml_classify_float"; "caml_sys_exit"; "ocamlcc_ba_info";
     "ocamlcc_ba_read_bytes"; "caml_atomic_make_contended"; "caml_sys_argv"; "caml_sys_getenv_opt";
     "caml_sys_file_exists"; "caml_sys_time"; "caml_sys_random_seed"; "caml_ml_mutex_new";
     "caml_ml_mutex_try_lock"; "caml_ml_condition_new"; "caml_ml_condition_signal";
     "caml_ml_condition_broadcast"; "caml_ml_thread_self"; "caml_ml_thread_id";
     "caml_ml_thread_yield"; "caml_ml_thread_delay_us"; "caml_ml_thread_set_name";
     "caml_ml_cpu_relax"; "caml_ml_cpu_count"; "caml_exp_float"; "caml_exp2_float";
     "caml_expm1_float"; "caml_log_float"; "caml_log10_float"; "caml_log2_float"; "caml_log1p_float";
     "caml_sin_float"; "caml_cos_float"; "caml_tan_float"; "caml_asin_float"; "caml_acos_float";
     "caml_atan_float"; "caml_sinh_float"; "caml_cosh_float"; "caml_tanh_float"; "caml_asinh_float";
     "caml_acosh_float"; "caml_atanh_float"; "caml_cbrt_float"; "caml_erf_float"; "caml_erfc_float";
     "caml_trunc_float"; "caml_round_float"; "caml_signbit_float"; "caml_frexp_float";
     "caml_modf_float"; "caml_lazy_make_block"; "caml_lazy_make_forward";
     "caml_lazy_update_to_forcing"; "caml_lazy_reset_to_lazy"; "caml_lazy_update_to_forward";
     "caml_obj_dup"; "caml_obj_reachable_words"; "caml_gc_counters"; "caml_gc_minor_words";
     "caml_gc_get"; "caml_gc_set"; "caml_memprof_is_sampling"; "caml_memprof_stop";
     "caml_memprof_discard"; "caml_ml_gc_ramp_down"; "caml_gc_tweak_get";
     "caml_gc_tweak_list_active"; "caml_sys_get_stdlib_dirs"; "caml_sys_time_include_children"];
  add 2
    ["caml_update_dummy"; "caml_update_dummy_lazy"; "caml_format_float"; "caml_fmod_float";
     "caml_copysign_float"; "caml_atomic_load_field"; "caml_power_float"; "caml_atan2_float";
     "caml_hypot_float"; "caml_nextafter_float"; "caml_ldexp_float"; "caml_obj_field";
     "caml_obj_with_tag"; "caml_obj_add_offset"; "caml_obj_raw_field"; "caml_gc_tweak_set";
     "caml_get_public_method"; "ocamlcc_self_method"; "caml_get_continuation_callstack"];
  add 3
    ["ocamlcc_bulk_array_sub"; "caml_alloc_stack"; "caml_atomic_exchange_field";
     "caml_atomic_fetch_add_field"; "caml_hexstring_of_float"; "caml_fma_float";
     "caml_obj_set_field"; "caml_obj_set_raw_field"];
  add 4 ["caml_continuation_use_and_update_handler_noexc"; "caml_atomic_cas_field"];

  add ~raises:true 0 ["ocamlcc_pipe"];
  add ~raises:true 1
    ["ocamlcc_weak_create"; "caml_float_of_string"; "ocamlcc_raw_fd_size"; "caml_sys_getenv";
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
    ["ocamlcc_arc_is_shared"; "caml_sys_convert_signal_number"; "caml_sys_rev_convert_signal_number";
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

  (* Some machine operations are lowered directly and carry no C-call ABI. *)
  List.iter (fun name -> Hashtbl.add entries name Immediate_builtin)
    ["caml_array_length"; "caml_bytes_length"; "caml_int_compare"; "caml_obj_is_int";
     "caml_obj_set_tag"; "caml_obj_size"; "caml_string_length"; "ocamlcc_arc_collect";
     "ocamlcc_arc_live"; "ocamlcc_arc_reuse"; "ocamlcc_arc_slab_count";
     "ocamlcc_arc_live_bytes"; "ocamlcc_arc_cycle_roots"; "ocamlcc_arc_local_magazine_slots";
     "ocamlcc_process_rss_bytes"; "ocamlcc_process_peak_rss_bytes"];
  entries

let find_opt name =
  match Hashtbl.find_opt table name with
  | Some (External { abi; _ }) -> Some abi
  | Some Immediate_builtin | None -> None

let find name =
  match find_opt name with
  | Some abi -> abi
  | None -> { argc = 0; raises = true; yields = true }

let is_known name = Option.is_some (find_opt name)

let returns_imm name =
  match Hashtbl.find_opt table name with
  | Some (Immediate_builtin | External { immediate = true; _ }) -> true
  | Some (External { immediate = false; _ }) | None -> false
