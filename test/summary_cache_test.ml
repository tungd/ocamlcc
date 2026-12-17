let fingerprint_of modules symbol =
  Sys_util.with_temp_dir "sum-fp" (fun dir ->
    let t = Capability_analysis.create () in
    List.iter (fun (modname, code) ->
      let ml = Filename.concat dir (String.uncapitalize_ascii modname ^ ".ml") in
      Sys_util.write_file ml code;
      let ast = Frontend.parse_file Parse.implementation ~filename:ml ml in
      let output_prefix = Filename.concat dir (String.uncapitalize_ascii modname) in
      match Frontend.with_implementation ~ast ~include_dirs:[dir] ~hidden_include_dirs:[]
          ~output_prefix ~emit_cmi:true ~nostdlib:false ~no_alias_deps:false
          ~open_modules:[] ~filename:ml ~modname ""
          (fun _ impl ->
            Capability_analysis.add_implementation t ~modname impl.structure impl.signature)
      with
      | Ok () -> ()
      | Error e -> failwith e.Frontend.msg) modules;
    let solved = Capability_analysis.solve t in
    match Capability_analysis.definition_fingerprint solved symbol with
    | Some fp -> fp
    | None -> failwith ("missing definition_fingerprint for " ^ symbol))

let () =
  (* 1. Semantic_summary formatting & JSON *)
  let loc : Location.t = {
    loc_start = { pos_fname = "src/demo.ml"; pos_lnum = 12; pos_bol = 100; pos_cnum = 104 };
    loc_end = { pos_fname = "src/demo.ml"; pos_lnum = 12; pos_bol = 100; pos_cnum = 110 };
    loc_ghost = false;
  } in
  let s : Semantic_summary.t = {
    symbol = "Demo.f";
    fact = "ensures r >= 0";
    status = "proved";
    location = Some loc;
    path = Some "Config.present -> Sys.file_exists";
    caller_count = 3;
    test_count = 2;
  } in
  let compact = Semantic_summary.format_compact s in
  assert (String.length compact > 0);
  assert (Option.is_some (try Some (Str.search_forward (Str.regexp_string "Demo.f") compact 0) with Not_found -> None));
  assert (Option.is_some (try Some (Str.search_forward (Str.regexp_string "proved") compact 0) with Not_found -> None));
  assert (Option.is_some (try Some (Str.search_forward (Str.regexp_string "src/demo.ml:12:5") compact 0) with Not_found -> None));
  assert (Option.is_some (try Some (Str.search_forward (Str.regexp_string "via Config.present -> Sys.file_exists") compact 0) with Not_found -> None));
  assert (Option.is_some (try Some (Str.search_forward (Str.regexp_string "(3 callers, 2 tests)") compact 0) with Not_found -> None));
  let js = Semantic_summary.to_json s in
  assert (String.contains js '{');
  assert (Option.is_some (try Some (Str.search_forward (Str.regexp_string "\"caller_count\":3") js 0) with Not_found -> None));

  (* 2. Summary_cache round-trip and invalidation *)
  Sys_util.with_temp_dir "sum-cache" (fun root ->
    let orig_cache = Sys.getenv_opt "OCPKG_CACHE" in
    Unix.putenv "OCPKG_CACHE" (Filename.concat root "global-cache");
    Fun.protect ~finally:(fun () ->
      match orig_cache with
      | Some v -> Unix.putenv "OCPKG_CACHE" v
      | None -> Unix.putenv "OCPKG_CACHE" "") (fun () ->
      let cache =
        match Summary_cache.create ~root with
        | Ok c -> c
        | Error e -> failwith e
      in
      let k1 = Summary_cache.key ~target_bits:63 ~symbol:"Parser.accepts"
        ~contract:"r = accepts n needs {}" ~body_digest:"abc" ~imports_digest:"imp1" in
      let k_contract = Summary_cache.key ~target_bits:63 ~symbol:"Parser.accepts"
        ~contract:"r = accepts n needs {filesystem}" ~body_digest:"abc" ~imports_digest:"imp1" in
      let k_body = Summary_cache.key ~target_bits:63 ~symbol:"Parser.accepts"
        ~contract:"r = accepts n needs {}" ~body_digest:"def" ~imports_digest:"imp1" in
      let k_imp = Summary_cache.key ~target_bits:63 ~symbol:"Parser.accepts"
        ~contract:"r = accepts n needs {}" ~body_digest:"abc" ~imports_digest:"imp2" in
      let k_bits = Summary_cache.key ~target_bits:31 ~symbol:"Parser.accepts"
        ~contract:"r = accepts n needs {}" ~body_digest:"abc" ~imports_digest:"imp1" in
      assert (k1 <> k_contract && k1 <> k_body && k1 <> k_imp && k1 <> k_bits);
      assert (Summary_cache.lookup cache ~key:k1 = None);
      let entry : Summary_cache.entry = {
        status = "conflict";
        reason = "+filesystem via Config.present -> Sys.file_exists";
        via = ["Config.present -> Sys.file_exists"];
        forbidden = ["filesystem"];
        unknowns = [];
        assumptions = ["Eqaf.equal"];
      } in
      Summary_cache.store cache ~key:k1 entry;
      assert (Summary_cache.lookup cache ~key:k1 = Some entry);
      assert (Summary_cache.lookup cache ~key:k_contract = None);
      assert (Summary_cache.lookup cache ~key:k_body = None);
      assert (Summary_cache.lookup cache ~key:k_imp = None);
      assert (Summary_cache.lookup cache ~key:k_bits = None)));

  (* 3. Definition fingerprint stability vs callee change invalidation *)
  let config_pure = "let present () = true\n" in
  let config_fs = "let present () = Sys.file_exists \"cfg\"\n" in
  let parser_v1 = "let accepts n = let _ = Config.present () in n >= 0\n" in
  let parser_with_unrelated =
    "\n(* extra comment *)\nlet helper_a x = x + 1\n\n" ^ parser_v1 ^ "\nlet helper_b x = (fun y -> y + 2) x\n"
  in
  let fp1 = fingerprint_of ["Config", config_pure; "Parser", parser_v1] "Parser.accepts" in
  let fp2 = fingerprint_of ["Config", config_pure; "Parser", parser_with_unrelated] "Parser.accepts" in
  let fp3 = fingerprint_of ["Config", config_fs; "Parser", parser_v1] "Parser.accepts" in
  assert (fp1 = fp2);
  assert (fp1 <> fp3);
  print_endline "summary_cache_test: ok"
