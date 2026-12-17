let require = function Ok v -> v | Error msg -> failwith msg

let write_bytes path body =
  Sys_util.mkdir_p (Filename.dirname path);
  Sys_util.write_file path body

let mk_entry ~store ~key_hex ~payload ~mtime =
  let entry = Filename.concat store key_hex in
  let data = Filename.concat entry "data" in
  let payload_path = Filename.concat data "unit.o" in
  write_bytes payload_path payload;
  let digest = Sha256.to_hex (Sha256.tree_hash data |> require) in
  write_bytes (Filename.concat entry "digest") (digest ^ "\n");
  let marker = Filename.concat entry "last-used" in
  write_bytes marker "";
  Unix.utimes marker mtime mtime;
  entry

let hex_of n = Sha256.to_hex (Sha256.string (string_of_int n))

let () =
  Sys_util.with_temp_dir "pkg-prune-test-" (fun root ->
    let ws = Filename.concat root "ws" in
    let shared = Filename.concat root "shared" in
    let store = Filename.concat shared "unit" in
    let now = 2_000_000_000.0 in
    let old_t = now -. (10.0 *. 86400.0) in
    let mid_t = now -. (2.0 *. 86400.0) in
    let new_t = now -. 60.0 in

    let k_old = hex_of 1 in
    let k_mid = hex_of 2 in
    let k_leased = hex_of 3 in
    let payload = String.make 8192 'P' in
    let e_old = mk_entry ~store ~key_hex:k_old ~payload ~mtime:old_t in
    let e_mid = mk_entry ~store ~key_hex:k_mid ~payload ~mtime:mid_t in
    let e_leased = mk_entry ~store ~key_hex:k_leased ~payload ~mtime:old_t in

    let stale_stage = Filename.concat store ".stage-999999999-abc/data/partial.o" in
    write_bytes stale_stage "partial";
    let unsealed = Filename.concat store (hex_of 99 ^ "/data/unsealed.o") in
    write_bytes unsealed "broken";

    let archive = Filename.concat shared "archives/pkg.tar.gz" in
    let vendor = Filename.concat ws "vendor/lib/a.ml" in
    let bin_out = Filename.concat ws ".ocpkg/bin/app" in
    let ws_unit = mk_entry ~store:(Filename.concat ws ".ocpkg/cache/unit")
        ~key_hex:(hex_of 4) ~payload ~mtime:old_t in
    write_bytes archive "archive-bytes";
    write_bytes vendor "source-bytes";
    write_bytes bin_out "bin-bytes";

    (* Hold a reader lease on k_leased from a child process. *)
    let key_obj = Sha256.string "3" in
    let ready_r, ready_w = Unix.pipe ~cloexec:true () in
    let done_r, done_w = Unix.pipe ~cloexec:true () in
    flush_all ();
    match Unix.fork () with
    | 0 ->
        Unix.close ready_r;
        Unix.close done_w;
        let _l = Build_cache.acquire_lease ~store ~key:key_obj in
        ignore (Unix.write ready_w (Bytes.of_string "1") 0 1);
        Unix.close ready_w;
        let b = Bytes.create 1 in
        (try ignore (Unix.read done_r b 0 1) with _ -> ());
        Unix._exit 0
    | pid ->
        Unix.close ready_w;
        Unix.close done_r;
        Fun.protect
          ~finally:(fun () ->
            (try Unix.close done_w with Unix.Unix_error _ -> ());
            ignore (Unix.waitpid [] pid))
          (fun () ->
            let b = Bytes.create 1 in
            assert (Unix.read ready_r b 0 1 = 1);
            Unix.close ready_r;

            let dry = Pkg_prune.prune ~now ~workspace:ws ~shared_cache:shared
                { dry_run = true; max_age_days = Some 5.0; max_size_mb = None;
                  include_workspace = true; json = false } |> require in
            assert dry.dry_run;
            assert (dry.actual_reclaimed_bytes = 0L);
            assert (dry.estimated_reclaimable_bytes > 0L);
            assert (dry.skipped_leased >= 1);
            assert (Sys.file_exists e_old);
            assert (Sys.file_exists ws_unit);
            assert (Sys.file_exists stale_stage);

            let applied = Pkg_prune.prune ~now ~workspace:ws ~shared_cache:shared
                { dry_run = false; max_age_days = Some 5.0; max_size_mb = None;
                  include_workspace = true; json = false } |> require in
            assert (not applied.dry_run);
            assert (applied.actual_reclaimed_bytes > 0L);
            assert (applied.corrupt_or_temp_removed >= 2);
            assert (applied.skipped_leased >= 1);
            assert (not (Sys.file_exists e_old));
            assert (not (Sys.file_exists ws_unit));
            assert (not (Sys.file_exists stale_stage));
            assert (not (Sys.file_exists (Filename.concat store (hex_of 99))));
            assert (Sys.file_exists e_mid);
            assert (Sys.file_exists e_leased);

            let json = Pkg_prune.format_json applied in
            assert (String.contains json '{');
            assert (Sys.file_exists archive);
            assert (Sys.file_exists vendor);
            assert (Sys.file_exists bin_out);

            (* Max-size-mb 0 prunes remaining unleased e_mid while keeping e_leased. *)
            let e_fresh = mk_entry ~store ~key_hex:(hex_of 5) ~payload ~mtime:new_t in
            let sized = Pkg_prune.prune ~now ~workspace:ws ~shared_cache:shared
                { dry_run = false; max_age_days = None; max_size_mb = Some 0L;
                  include_workspace = false; json = false } |> require in
            assert (sized.skipped_leased >= 1);
            assert (not (Sys.file_exists e_mid));
            assert (not (Sys.file_exists e_fresh));
            assert (Sys.file_exists e_leased);
            assert (Sys.file_exists archive);
            assert (Sys.file_exists vendor);
            assert (Sys.file_exists bin_out)))
