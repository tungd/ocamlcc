let write_bytes path body =
  Sys_util.mkdir_p (Filename.dirname path);
  Sys_util.write_file path body

let find_category report id =
  List.find (fun (c : Pkg_disk.category_metrics) -> c.id = id) report.Pkg_disk.categories

let () =
  Sys_util.with_temp_dir "pkg-disk-test-" (fun root ->
    let ws = Filename.concat root "ws" in
    let shared = Filename.concat root "shared" in
    let payload = String.make 8192 'A' in
    let other_payload = String.make 8192 'B' in

    let v1 = Filename.concat ws "vendor/pkg/a.ml" in
    let v2 = Filename.concat ws "vendor/pkg/b_dup.ml" in
    let v3 = Filename.concat ws "vendor/pkg/c_hardlink.ml" in
    let v4 = Filename.concat ws "vendor/pkg/d_unique.ml" in
    write_bytes v1 payload;
    write_bytes v2 payload;
    Unix.link v1 v3;
    write_bytes v4 other_payload;

    let stage_tmp = Filename.concat ws ".ocpkg/cache/unit/.stage-123-abc/data/x.o" in
    let tmp_file = Filename.concat ws ".ocpkg/cache/unit/y.tmp" in
    let proof_file = Filename.concat ws ".ocpkg/cache/proof/k.proved" in
    let exe_file = Filename.concat ws ".ocpkg/bin/app" in
    let dsym_file = Filename.concat ws ".ocpkg/bin/app.dSYM/Contents/Resources/DWARF/app" in
    write_bytes stage_tmp "temp1";
    write_bytes tmp_file "temp2";
    write_bytes proof_file "proof";
    write_bytes exe_file "binary";
    write_bytes dsym_file "dwarf";

    let sc_pkg = Filename.concat shared "pkg/k1/data/lib.a" in
    let sc_dup = Filename.concat shared "archives/copy.tar.gz" in
    let sc_stage = Filename.concat shared "pkg/.stage-99/data/partial" in
    write_bytes sc_pkg other_payload;
    write_bytes sc_dup payload;
    write_bytes sc_stage "staged";

    let report =
      match Pkg_disk.analyze ~workspace:ws ~shared_cache:shared () with
      | Ok r -> r
      | Error msg -> failwith msg
    in

    let vendor = find_category report "vendor" in
    assert (vendor.files = 4);
    assert (vendor.unique_inodes = 3);
    assert (vendor.logical_bytes = 24576L);
    assert (vendor.duplicate_content_bytes = 8192L);

    let temp = find_category report "temporary" in
    assert (temp.files = 3);
    assert (temp.logical_bytes = 16L);

    let solver = find_category report "solver" in
    assert (solver.files = 1);
    assert (solver.logical_bytes = 5L);

    let debug = find_category report "debug_info" in
    assert (debug.files = 1);
    assert (debug.logical_bytes = 5L);

    let exes = find_category report "executables" in
    assert (exes.files = 1);
    assert (exes.logical_bytes = 6L);

    assert (report.shared_extents = "unknown");

    let json = Pkg_disk.format_json report in
    let contains pat =
      try ignore (Str.search_forward (Str.regexp_string pat) json 0); true
      with Not_found -> false
    in
    assert (contains "\"shared_extents\":null");
    assert (contains "\"duplicate_content_bytes\":8192");
    assert (contains "\"id\":\"solver\"");
    let text = Pkg_disk.format_text report in
    assert (try ignore (Str.search_forward (Str.regexp_string "Shared extents: unknown") text 0); true
            with Not_found -> false))
