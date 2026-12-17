let () =
  Compmisc.init_path ();
  let run_multi modules =
    let t = Capability_analysis.create () in
    List.iter (fun (modname, code) ->
      let lex = Lexing.from_string code in
      Lexing.set_filename lex (String.uncapitalize_ascii modname ^ ".ml");
      let tree, sg, _, _, _ =
        Typemod.type_structure (Compmisc.initial_env ()) (Parse.implementation lex)
      in
      Capability_analysis.add_implementation t ~modname tree sg) modules;
    Capability_analysis.solve t
  in

  (* 1. Direct filesystem, clock, network, unused ref, partial app, init separation *)
  let res = run_multi [
    "Demo", {|
      external mk_sock : int -> int -> int -> bool -> int = "arc_unix_socket"

      let init_check = Sys.file_exists "/etc/hosts"

      let direct_fs p = Sys.file_exists p
      let direct_clock () = Sys.time ()
      let direct_net () = mk_sock 0 0 0 false

      let unused_ref n =
        let _ = Sys.file_exists in
        n >= 0

      let unused_lambda n =
        let _ = fun p -> Sys.file_exists p in
        n >= 0

      let two_arg a b =
        let _ = b in
        Sys.file_exists a

      let partial_only () =
        let _f = two_arg "x" in
        true

      let saturated () = two_arg "x" "y"

      let local_alias p =
        let f = Sys.file_exists in
        f p

      let pipe_call p = p |> Sys.file_exists

      let caught_exn p =
        try Sys.file_exists p with Not_found -> false

      let shadowing p =
        let module Sys = struct let file_exists _ = false end in
        Sys.file_exists p

      let rec even n = if n = 0 then true else odd (n - 1)
      and odd n = if n = 0 then false else even (n - 1)

      let rec ping n = if n <= 0 then true else pong (n - 1)
      and pong n = if n <= 0 then direct_fs "/tmp" else ping (n - 1)

      let opaque_cb f x = f x

      let mixed_fs_and_cb f x =
        if x > 0 then direct_fs "/tmp" else f x

      external custom_c : int -> int = "my_custom_c_stub"
      let calls_custom x = custom_c x
    |}
  ] in
  let check sym expected_caps expected_closed =
    match Capability_analysis.find res sym with
    | None -> failwith ("missing summary for " ^ sym)
    | Some s ->
        let got_caps = List.map fst s.capabilities in
        assert (got_caps = expected_caps);
        assert ((s.unknowns = []) = expected_closed);
        s
  in
  let s_fs = check "Demo.direct_fs" [Contracts.Filesystem] true in
  assert (List.assoc Contracts.Filesystem s_fs.capabilities = ["Sys.file_exists"]);
  let _ = check "Demo.direct_clock" [Contracts.Clock] true in
  let _ = check "Demo.direct_net" [Contracts.Network] true in
  let _ = check "Demo.unused_ref" [] true in
  let _ = check "Demo.unused_lambda" [] true in
  let _ = check "Demo.partial_only" [] true in
  let s_sat = check "Demo.saturated" [Contracts.Filesystem] true in
  assert (List.assoc Contracts.Filesystem s_sat.capabilities = ["Demo.two_arg"; "Sys.file_exists"]);
  let _ = check "Demo.local_alias" [Contracts.Filesystem] true in
  let _ = check "Demo.pipe_call" [Contracts.Filesystem] true in
  let _ = check "Demo.caught_exn" [Contracts.Filesystem] true in
  let _ = check "Demo.shadowing" [] true in
  let _ = check "Demo.even" [] true in
  let _ = check "Demo.odd" [] true in
  let s_ping = check "Demo.ping" [Contracts.Filesystem] true in
  assert (List.assoc Contracts.Filesystem s_ping.capabilities = ["Demo.pong"; "Demo.direct_fs"; "Sys.file_exists"]);
  let s_cb = check "Demo.opaque_cb" [] false in
  assert (Capability_analysis.format_summary s_cb = "{} (incomplete)");
  let s_mixed = check "Demo.mixed_fs_and_cb" [Contracts.Filesystem] false in
  assert (Capability_analysis.format_summary s_mixed = "{filesystem} (incomplete)");
  let _ = check "Demo.calls_custom" [] false in
  assert (List.mem "arc_unix_socket" (Capability_analysis.native_externals res "Demo.direct_net"));
  (match Capability_analysis.module_init res "Demo" with
   | Some s -> assert (List.map fst s.capabilities = [Contracts.Filesystem])
   | None -> failwith "missing module init");

  (* 2. Cross-module Parser -> Config -> Sys.file_exists inside Temp dir with real .cmi! *)
  Sys_util.with_temp_dir "cap-cross" (fun dir ->
    let compile_unit modname src =
      let ml = Filename.concat dir (String.uncapitalize_ascii modname ^ ".ml") in
      Sys_util.write_file ml src;
      let ast = Frontend.parse_file Parse.implementation ~filename:ml ml in
      let output_prefix = Filename.concat dir (String.uncapitalize_ascii modname) in
      match Frontend.with_implementation ~ast ~include_dirs:[dir] ~hidden_include_dirs:[]
          ~output_prefix ~emit_cmi:true ~nostdlib:false ~no_alias_deps:false
          ~open_modules:[] ~filename:ml ~modname ""
          (fun _ impl -> impl.structure, impl.signature)
      with
      | Ok pair -> pair
      | Error e -> failwith e.Frontend.msg
    in
    let cfg_s, cfg_sig = compile_unit "Config" "let present () = Sys.file_exists \"cfg\"\n" in
    let par_s, par_sig = compile_unit "Parser" "let accepts n = let _ = Config.present () in n >= 0\n" in
    let t = Capability_analysis.create () in
    Capability_analysis.add_implementation t ~modname:"Config" cfg_s cfg_sig;
    Capability_analysis.add_implementation t ~modname:"Parser" par_s par_sig;
    let res = Capability_analysis.solve t in
    match Capability_analysis.find res "Parser.accepts" with
    | Some { capabilities = [Contracts.Filesystem, path]; unknowns = []; assumptions = [] } ->
        assert (Capability_analysis.format_path path = "Config.present -> Sys.file_exists")
    | _ -> failwith "expected Parser.accepts -> Config.present -> Sys.file_exists");

  (* 3. Imported dependency contracts propagate capabilities and native assumptions *)
  Sys_util.with_temp_dir "cap-import" (fun dir ->
    let compile_unit modname src =
      let ml = Filename.concat dir (String.uncapitalize_ascii modname ^ ".ml") in
      Sys_util.write_file ml src;
      let ast = Frontend.parse_file Parse.implementation ~filename:ml ml in
      let output_prefix = Filename.concat dir (String.uncapitalize_ascii modname) in
      match Frontend.with_implementation ~ast ~include_dirs:[dir] ~hidden_include_dirs:[]
          ~output_prefix ~emit_cmi:true ~nostdlib:false ~no_alias_deps:false
          ~open_modules:[] ~filename:ml ~modname ""
          (fun _ impl -> impl.structure, impl.signature)
      with
      | Ok pair -> pair
      | Error e -> failwith e.Frontend.msg
    in
    let _ = compile_unit "Extclock" "let gettimeofday () = 0.0\n" in
    let cal_s, cal_sig = compile_unit "Caller" "let now_helper () = Extclock.gettimeofday ()\n" in
    let t = Capability_analysis.create () in
    Capability_analysis.add_implementation t ~modname:"Caller" cal_s cal_sig;
    Capability_analysis.add_import t ~canonical:"Extclock.gettimeofday" ~display:"Extclock.gettimeofday"
      { capabilities = [Contracts.Clock, []];
        unknowns = [];
        assumptions = ["arc-unix Unix.gettimeofday (native arc_unix_gettimeofday)"] };
    let res = Capability_analysis.solve t in
    match Capability_analysis.find res "Caller.now_helper" with
    | Some { capabilities = [Contracts.Clock, path]; unknowns = [];
             assumptions = ["arc-unix Unix.gettimeofday (native arc_unix_gettimeofday)"] } ->
        assert (Capability_analysis.format_path path = "Extclock.gettimeofday")
    | _ -> failwith "expected imported assumption propagation")
