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

      external log2 : float -> float = "caml_log2_float"
      external string_ne : string -> string -> bool = "caml_string_notequal"
      external raw_access : string -> int -> int = "arc_unix_access"
      let pure_log2 x = log2 x
      let pure_string_ne a b = string_ne a b
      let direct_access p = raw_access p 0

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
  let _ = check "Demo.pure_log2" [] true in
  let _ = check "Demo.pure_string_ne" [] true in
  let _ = check "Demo.direct_access" [Contracts.Filesystem] true in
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
    | _ -> failwith "expected imported assumption propagation");

  (* 4. Higher-order callback effect propagation (same-module & cross-module & wrappers) *)
  Sys_util.with_temp_dir "cap-callback" (fun dir ->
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
    let trav_s, trav_sig = compile_unit "Iter" {|
      let rec traverse f xs =
        match xs with
        | [] -> true
        | x :: rest -> f x && traverse f rest
      let wrap f xs = traverse f xs
    |} in
    let use_s, use_sig = compile_unit "Use_iter" {|
      let pure_use xs = Iter.traverse (fun x -> x >= 0) xs
      let pure_via_wrap xs = Iter.wrap (fun x -> x >= 0) xs
      let fs_use xs = Iter.traverse (fun p -> Sys.file_exists p) xs
      let opaque_use f xs = Iter.traverse f xs
    |} in
    let t = Capability_analysis.create () in
    Capability_analysis.add_implementation t ~modname:"Iter" trav_s trav_sig;
    Capability_analysis.add_implementation t ~modname:"Use_iter" use_s use_sig;
    let res = Capability_analysis.solve t in
    (match Capability_analysis.find res "Iter.traverse" with
     | Some s -> assert (s.capabilities = [] && s.unknowns <> [])
     | None -> failwith "missing Iter.traverse");
    (match Capability_analysis.find res "Use_iter.pure_use" with
     | Some { capabilities = []; unknowns = []; _ } -> ()
     | Some s -> failwith ("expected pure_use closed {}, got " ^ Capability_analysis.format_summary s)
     | None -> failwith "missing Use_iter.pure_use");
    (match Capability_analysis.find res "Use_iter.pure_via_wrap" with
     | Some { capabilities = []; unknowns = []; _ } -> ()
     | Some s -> failwith ("expected pure_via_wrap closed {}, got " ^ Capability_analysis.format_summary s)
     | None -> failwith "missing Use_iter.pure_via_wrap");
    (match Capability_analysis.find res "Use_iter.fs_use" with
     | Some { capabilities = [Contracts.Filesystem, _]; unknowns = []; _ } -> ()
     | _ -> failwith "expected fs_use to inherit filesystem cleanly");
    (match Capability_analysis.find res "Use_iter.opaque_use" with
     | Some s -> assert (s.unknowns <> [])
     | None -> failwith "missing Use_iter.opaque_use"));

  (* 5. A call whose target the analysis cannot see must leave the summary
     open. Reporting it as closed turns [needs {}] into a false proof. *)
  let modules = [
    "Hooks", {|
      let hook = ref (fun () -> "")
      let latest = !hook
      let get () = !hook
      let call_twice f = f () ()
      let traverse f = function [] -> () | x :: _ -> f x
    |};
    "Escape", {|
      let hook = ref (fun () -> "")
      let hooks : (unit -> string) list ref = ref []
      let pure () = ""
      type box = { run : unit -> string }
      let box = { run = Sys.getcwd }

      let join_ref c = (if c then !hook else pure) ()
      let join_ref_flipped c = (if c then pure else !hook) ()
      let join_field c = (if c then box.run else pure) ()
      let join_match c = (match c with 0 -> pure | 1 -> !hook | _ -> pure) ()
      let join_try () = (try !hook with Not_found -> pure) ()

      let through_id () = Fun.id Sys.getcwd ()
      let through_default o = Option.value o ~default:pure ()
      let through_default_bound o =
        let f = Option.value o ~default:pure in f ()
      let through_flip () = Fun.flip (fun () p -> Sys.file_exists p) "/" ()
      let through_negate () = Fun.negate Sys.file_exists "/"
      let through_equal a b =
        Option.equal (fun p q -> Sys.file_exists p && q = "") a b
      let through_apply () = let app = ( @@ ) in app Sys.getcwd ()

      let cwd = lazy (Sys.getcwd ())
      let forced () = Lazy.force cwd
      let forced_param l = Lazy.force l
      let forced_pattern (lazy (v : string)) = v

      let call_all f =
        (match !hooks with f :: _ -> ignore (f ()) | [] -> ());
        ignore (f ())
      let same_name () = call_all pure

      let labelled ~a ~b = ignore b; a ()
      let reordered () = let p = labelled ~b:pure in p ~a:Sys.getcwd

      let rec even_hook n = if n = 0 then pure else odd_hook (n - 1)
      and odd_hook n = if n = 0 then !hook else even_hook (n - 1)
      let mutual () = even_hook 1 ()
    |};
    "Cross", {|
      let alias () = Hooks.latest ()
      let returned () = Hooks.get () ()
      let callback_result () = Hooks.call_twice (fun () -> Sys.getcwd)
      let callback_hook () = Hooks.call_twice (fun () -> !Hooks.hook)
      let nested () = Hooks.traverse (fun f -> ignore (f ())) !Escape.hooks
    |} ] in
  let res = Sys_util.with_temp_dir "cap-escape" (fun dir ->
    let t = Capability_analysis.create () in
    List.iter (fun (modname, src) ->
      let base = Filename.concat dir (String.uncapitalize_ascii modname) in
      let ml = base ^ ".ml" in
      Sys_util.write_file ml src;
      match Frontend.with_implementation ~ast:(Frontend.parse_file Parse.implementation ~filename:ml ml)
          ~include_dirs:[dir] ~hidden_include_dirs:[] ~output_prefix:base ~emit_cmi:true
          ~nostdlib:false ~no_alias_deps:false ~open_modules:[] ~filename:ml ~modname ""
          (fun _ impl -> impl.structure, impl.signature)
      with
      | Ok (structure, signature) ->
          Capability_analysis.add_implementation t ~modname structure signature
      | Error e -> failwith e.Frontend.msg) modules;
    Capability_analysis.solve t) in
  let false_proofs = List.filter (fun sym ->
    match Capability_analysis.find res sym with
    | Some { capabilities = []; unknowns = []; _ } -> true
    | Some _ -> false
    | None -> failwith ("missing summary for " ^ sym))
    [ "Escape.join_ref"; "Escape.join_ref_flipped"; "Escape.join_field";
      "Escape.join_match"; "Escape.join_try";
      "Escape.through_id"; "Escape.through_default"; "Escape.through_default_bound";
      "Escape.through_flip"; "Escape.through_negate"; "Escape.through_equal";
      "Escape.through_apply"; "Escape.forced"; "Escape.forced_param";
      "Escape.forced_pattern"; "Escape.same_name"; "Escape.reordered"; "Escape.mutual";
      "Cross.alias"; "Cross.returned"; "Cross.callback_result"; "Cross.callback_hook";
      "Cross.nested" ] in
  if false_proofs <> [] then
    failwith ("closed summaries for unresolved calls: " ^ String.concat ", " false_proofs);

  (* 6. Resolved targets must stay provable. *)
  let res = run_multi [ "Closed", {|
      let one () = 1
      let two () = 2
      let choose c = (if c then one else two) ()
      let diverging c = (if c then one else raise Exit) ()
      let failing c = (match c with 0 -> one | 1 -> failwith "no" | _ -> assert false) ()
      let number c = if c then one () else 0
      let curried a = fun b -> a + b
      let over a = curried a 1
      let identity x = Fun.id x
      let default o = Option.value o ~default:0
      let piped x = x |> succ |> curried 1
      let local_lazy x = let l = lazy (x + 1) in Lazy.force l
      let fs_lazy () = let l = lazy (Sys.getcwd ()) in Lazy.force l
    |} ] in
  let check sym caps =
    match Capability_analysis.find res sym with
    | Some s when List.map fst s.capabilities = caps && s.unknowns = [] -> ()
    | Some s -> failwith (sym ^ " lost precision: " ^ Capability_analysis.format_summary s
        ^ String.concat "; " (List.map (fun (u : Capability_analysis.unknown_edge) -> u.reason) s.unknowns))
    | None -> failwith ("missing summary for " ^ sym)
  in
  List.iter (fun name -> check ("Closed." ^ name) [])
    [ "choose"; "diverging"; "failing"; "number"; "over"; "identity"; "default";
      "piped"; "local_lazy" ];
  check "Closed.fs_lazy" [Contracts.Filesystem];

  (* 7. Higher-order channel helpers must not hide callback effects. *)
  let res = run_multi [ "ChannelCb", {|
      let hidden_clock p =
        In_channel.with_open_text p (fun _ -> ignore (Sys.time ()))
      let hidden_out p =
        Out_channel.with_open_text p (fun _ -> ignore (Sys.time ()))
    |} ] in
  List.iter (fun sym ->
    match Capability_analysis.find res sym with
    | Some s when s.unknowns = [] ->
        failwith (sym ^ " produced a closed summary despite unanalyzed callback")
    | Some _ -> ()
    | None -> failwith ("missing summary for " ^ sym))
    [ "ChannelCb.hidden_clock"; "ChannelCb.hidden_out" ];

  (* 8. Fingerprint must change when a callback passes a different external function. *)
  let fp_of body =
    let res = run_multi [ "Fp", "let apply g = g ()\nlet f () = " ^ body ] in
    match Capability_analysis.definition_fingerprint res "Fp.f" with
    | Some fp -> fp
    | None -> failwith "missing fingerprint for Fp.f"
  in
  let fp_pure = fp_of "apply ignore" in
  let fp_fs = fp_of "ignore (apply Sys.getcwd)" in
  if fp_pure = fp_fs then
    failwith "capability fingerprint collided for pure vs filesystem external callback";

  (* 9. Pure String.contains, higher-order List.fold_left, and direct external primitives. *)
  let res = run_multi [ "StdlibHo", {|
      external rewinddir : int -> unit = "arc_unix_rewinddir"
      let has_nul s = String.contains s '\000'
      let sum xs = List.fold_left (fun acc x -> acc + x) 0 xs
      let any_exists ps = List.fold_left (fun acc p -> acc || Sys.file_exists p) false ps
      let opaque_fold f xs = List.fold_left f 0 xs
      let calls_ext h = rewinddir h
    |} ] in
  (match Capability_analysis.find res "StdlibHo.has_nul" with
   | Some { capabilities = []; unknowns = []; _ } -> ()
   | _ -> failwith "expected String.contains to be pure and closed");
  (match Capability_analysis.find res "StdlibHo.sum" with
   | Some { capabilities = []; unknowns = []; _ } -> ()
   | _ -> failwith "expected pure List.fold_left to be closed");
  (match Capability_analysis.find res "StdlibHo.any_exists" with
   | Some { capabilities = [Contracts.Filesystem, _]; unknowns = []; _ } -> ()
   | _ -> failwith "expected filesystem List.fold_left to report filesystem");
  (match Capability_analysis.find res "StdlibHo.opaque_fold" with
   | Some s when s.unknowns <> [] -> ()
   | _ -> failwith "expected opaque List.fold_left to remain incomplete");
  (match Capability_analysis.find res "StdlibHo.rewinddir" with
   | Some { capabilities = [Contracts.Filesystem, _]; unknowns = []; _ } -> ()
   | _ -> failwith "expected direct external primitive rewinddir to report filesystem");
  (match Capability_analysis.find res "StdlibHo.calls_ext" with
   | Some { capabilities = [Contracts.Filesystem, _]; unknowns = []; _ } -> ()
   | _ -> failwith "expected caller of rewinddir to report filesystem")
