open Ocpkg_format
open Sys_util
open Result_syntax

type origin =
  | Inline of { package : string; file : string; line : int }
  | Sidecar of {
      package : string;
      version : string;
      pack_digest : string;
      file : string;
      line : int;
    }

type evidence =
  | Declared
  | Inferred
  | Proved
  | Assumed of string
  | Unsupported of string

type entry = {
  symbol : string;
  aliases : string list;
  package : string;
  spec : Contracts.t;
  origin : origin;
  needs_evidence : evidence option;
  value_evidence : evidence option;
  cmi : string;
  value_proof : Proof_check.imported option;
  resource_proof : Resource_analysis.result option;
  body_caps : Capability_analysis.summary option;
  assumptions : string list;
}

type store = entry list

let empty = []
let entries s = s

let find s symbol =
  List.find_opt (fun e -> e.symbol = symbol || List.mem symbol e.aliases) s

let origin_string = function
  | Inline { package; file; line } ->
      Printf.sprintf "inline %s %s:%d" package (Filename.basename file) line
  | Sidecar { package; version; pack_digest; file; line } ->
      let short = if String.length pack_digest >= 12 then String.sub pack_digest 0 12 else pack_digest in
      Printf.sprintf "sidecar %s@%s (%s) %s:%d" package version short (Filename.basename file) line

let evidence_string = function
  | Declared -> "declared"
  | Inferred -> "inferred"
  | Proved -> "proved"
  | Assumed reason -> "assumed (" ^ reason ^ ")"
  | Unsupported reason -> "unsupported (" ^ reason ^ ")"

let loc_line (loc : Location.t) = loc.loc_start.pos_lnum

let error_at (loc : Location.t) fmt =
  let p = loc.loc_start in
  Printf.ksprintf (fun msg ->
    Error (Printf.sprintf "%s:%d:%d: library contract: %s"
             p.pos_fname p.pos_lnum (p.pos_cnum - p.pos_bol + 1) msg)) fmt

let module_name_of_file path =
  Filename.basename path |> Filename.remove_extension |> String.capitalize_ascii

let cmi_for_unit ~wrapping ~exports ~cmi_dir unit_mod =
  let uncap = String.uncapitalize_ascii unit_mod in
  let file_if_exists p = if Sys.file_exists p then Some p else None in
  match wrapping with
  | Flat ->
      (match file_if_exists (Filename.concat cmi_dir (uncap ^ ".cmi")) with
       | Some path -> Ok (unit_mod, path, unit_mod, None)
       | None -> Error (Printf.sprintf "no compiled interface for module %s in %s" unit_mod cmi_dir))
  | Wrapped wrap ->
      let wrap_uncap = String.uncapitalize_ascii wrap in
      if unit_mod = wrap then
        match file_if_exists (Filename.concat cmi_dir (wrap_uncap ^ ".cmi")) with
        | Some path -> Ok (wrap, path, wrap, None)
        | None -> Error (Printf.sprintf "no compiled wrapper interface %s.cmi in %s" wrap cmi_dir)
      else begin
        let hidden = exports <> [] && not (List.mem unit_mod exports) in
        if hidden then
          Error (Printf.sprintf "module %s is not exported by %s" unit_mod wrap)
        else
          let priv_name = wrap ^ "__" ^ unit_mod in
          let priv_cmi = Filename.concat (Filename.concat cmi_dir "private")
              (String.uncapitalize_ascii priv_name ^ ".cmi") in
          match file_if_exists priv_cmi with
          | Some path ->
              let wrap_cmi = Filename.concat cmi_dir (wrap_uncap ^ ".cmi") in
              if Sys.file_exists wrap_cmi then
                let info = Cmi_format.read_cmi wrap_cmi in
                let exported_sub = List.exists (function
                  | Types.Sig_module (id, _, _, _, Exported) -> Ident.name id = unit_mod
                  | _ -> false) info.cmi_sign
                in
                let direct_in_wrap = List.exists (function
                  | Types.Sig_value _ -> true
                  | _ -> false) info.cmi_sign
                in
                if exported_sub || not direct_in_wrap then
                  Ok (wrap ^ "." ^ unit_mod, path, priv_name, Some priv_name)
                else
                  Error (Printf.sprintf "module %s is not exported by %s" unit_mod wrap)
              else
                Ok (wrap ^ "." ^ unit_mod, path, priv_name, Some priv_name)
          | None ->
              Error (Printf.sprintf "missing compiled module %s.%s in %s" wrap unit_mod cmi_dir)
      end

let find_exported_value signature name =
  let rec scan = function
    | [] -> `Missing
    | Types.Sig_value (id, vd, visibility) :: _ when Ident.name id = name ->
        (match visibility with
         | Types.Exported -> `Found vd
         | Types.Hidden -> `Private)
    | _ :: rest -> scan rest
  in
  scan signature

let load_inline_only ~package ~wrapping ~exports ~cmi_dir ~mli_files =
  let* items =
    Result_list.map (fun mli_path ->
      let source = read_file mli_path in
      let* specs = Contracts.parse ~filename:mli_path source in
      if specs = [] then Ok []
      else
        let unit_mod = module_name_of_file mli_path in
        let* public_prefix, cmi_path, internal_unit, alias_prefix =
          cmi_for_unit ~wrapping ~exports ~cmi_dir unit_mod
          |> Result.map_error (fun msg -> Printf.sprintf "%s:1:1: %s" mli_path msg)
        in
        let cmi = Cmi_format.read_cmi cmi_path in
        let _ = internal_unit in
        Result_list.map (fun (spec : Contracts.t) ->
          match find_exported_value cmi.cmi_sign spec.name with
          | `Missing -> error_at spec.loc "declaration %s.%s is not exported" public_prefix spec.name
          | `Private -> error_at spec.loc "declaration %s.%s is private" public_prefix spec.name
          | `Found _ ->
              let symbol = public_prefix ^ "." ^ spec.name in
              let aliases = match alias_prefix with
                | Some p -> [p ^ "." ^ spec.name]
                | None -> []
              in
              Ok {
                symbol; aliases; package; spec; cmi=cmi_path; value_proof=None; resource_proof=None;
                origin = Inline { package; file = mli_path; line = loc_line spec.loc };
                needs_evidence = Option.map (fun _ -> Declared) spec.needs;
                value_evidence =
                  if spec.requires <> [] || spec.ensures <> [] || spec.writes <> None then Some Declared else None;
                body_caps = None;
                assumptions = [];
              }) specs) mli_files
  in
  Ok (List.concat items)

let types_equal env t1 t2 =
  Ctype.is_moregeneral env t1 t2 && Ctype.is_moregeneral env t2 t1

let validate_sidecar_file ~stdlib_dir ~include_dirs ~hidden_include_dirs ~wrapping ~exports
    ~package ~version ~pack_digest ~cmi_dir mlc_path =
  let source = read_file mlc_path in
  let* specs = Contracts.parse ~filename:mlc_path source in
  (* A sparse pack can describe a public submodule in its own file,
     e.g. curl.Multi.mlc. Only the compilation unit has a CMI. *)
  let parts = String.split_on_char '.' (module_name_of_file mlc_path) in
  let unit_mod, nested = List.hd parts, List.tl parts in
  let* public_prefix, cmi_path, _, alias_prefix =
    cmi_for_unit ~wrapping ~exports ~cmi_dir unit_mod
    |> Result.map_error (fun msg -> Printf.sprintf "%s:1:1: library contract: %s" mlc_path msg)
  in
  let qualify prefix = String.concat "." (prefix :: nested) in
  let public_prefix = qualify public_prefix and alias_prefix = Option.map qualify alias_prefix in
  let cmi = Cmi_format.read_cmi cmi_path in
  let* signature = Result_list.fold_left (fun sg name ->
    match List.find_map (function
      | Types.Sig_module (id, _, {md_type=Mty_signature children; _}, _, Exported)
        when Ident.name id = name -> Some children
      | _ -> None) sg with
    | Some sg -> Ok sg
    | None -> Error (Printf.sprintf "%s:1:1: library contract: no exported signature for %s"
        mlc_path public_prefix)) cmi.cmi_sign nested in
  (* Type a wrapped member in its own alias environment, after the
     export check. The consumer's load path stays unchanged. *)
  let dirs = cmi_dir :: include_dirs @ [stdlib_dir] in
  let private_dir = Filename.concat cmi_dir "private" in
  let dirs, hidden, open_modules = match wrapping with
    | Wrapped wrap when unit_mod <> wrap ->
        private_dir :: dirs, hidden_include_dirs, [wrap ^ "__"]
    | _ -> dirs, private_dir :: hidden_include_dirs, []
  in
  let no_alias_deps = open_modules <> [] in
  let find_sidecar_val sg name =
    List.find_map (function
      | Types.Sig_value (id, vd, _) when Ident.name id = name -> Some vd
      | _ -> None) sg
  in
  let* checked =
    Frontend.with_interface_env ~include_dirs:dirs ~hidden_include_dirs:hidden
      ~nostdlib:true ~no_alias_deps ~open_modules ~filename:mlc_path source
      (fun base_env parsetree ->
        let opened_env = match Env.open_pers_signature cmi.cmi_name base_env with
          | Ok env -> env
          | Error `Not_found -> base_env
        in
        let typed = Typemod.type_interface opened_env parsetree in
        let find_actual_val name fallback_vd =
          let lid = Option.get (Longident.unflatten (cmi.cmi_name :: nested @ [name])) in
          try snd (Env.find_value_by_name lid base_env) with Not_found -> fallback_vd
        in
        Result_list.map (fun (spec : Contracts.t) ->
          match find_exported_value signature spec.name with
          | `Missing ->
              error_at spec.loc "%s.%s does not exist in compiled interface %s"
                public_prefix spec.name (Filename.basename cmi_path)
          | `Private ->
              error_at spec.loc "%s.%s is private in compiled interface %s"
                public_prefix spec.name (Filename.basename cmi_path)
          | `Found fallback_vd ->
              let actual_vd = find_actual_val spec.name fallback_vd in
              match find_sidecar_val typed.sig_type spec.name with
              | None -> error_at spec.loc "internal error: missing sidecar declaration %s" spec.name
              | Some sidecar_vd ->
                  if not (types_equal typed.sig_final_env sidecar_vd.val_type actual_vd.val_type) then
                    let expected = Printtyp.wrap_printing_env ~error:true typed.sig_final_env (fun () ->
                      Format.asprintf "%a" Printtyp.type_scheme actual_vd.val_type) in
                    let got = Printtyp.wrap_printing_env ~error:true typed.sig_final_env (fun () ->
                      Format.asprintf "%a" Printtyp.type_scheme sidecar_vd.val_type) in
                    error_at spec.loc "signature mismatch for %s.%s: expected %s, got %s"
                      public_prefix spec.name expected got
                  else
                    let symbol = public_prefix ^ "." ^ spec.name in
                    let aliases = match alias_prefix with
                      | Some p -> [p ^ "." ^ spec.name]
                      | None -> []
                    in
                    Ok {
                      symbol; aliases; package; spec; cmi=cmi_path; value_proof=None; resource_proof=None;
                      origin = Sidecar { package; version; pack_digest; file = mlc_path; line = loc_line spec.loc };
                      needs_evidence = Option.map (fun _ -> Declared) spec.needs;
                      value_evidence =
                        if spec.requires <> [] || spec.ensures <> [] || spec.writes <> None then Some Declared else None;
                      body_caps = None;
                      assumptions = [];
                    }) specs)
    |> Result.map_error (fun e -> e.Frontend.msg)
  in
  checked

let validate_sidecar ~stdlib_dir ~include_dirs ~hidden_include_dirs ~wrapping ~exports
    ~package ~version ~pack_digest ~pack_dir ~cmi_dir =
  if not (Sys.file_exists pack_dir) then Ok []
  else
    let mlcs =
      Sys.readdir pack_dir |> Array.to_list |> List.sort String.compare
      |> List.filter (fun f -> Filename.check_suffix f ".mlc")
      |> List.map (Filename.concat pack_dir)
    in
    let+ groups = Result_list.map
      (validate_sidecar_file ~stdlib_dir ~include_dirs ~hidden_include_dirs
         ~wrapping ~exports ~package ~version ~pack_digest ~cmi_dir) mlcs
    in
    List.concat groups

let merge_entries inline sidecar =
  let tbl = Hashtbl.create 16 in
  List.iter (fun e -> Hashtbl.replace tbl e.symbol e) inline;
  let+ () =
    Result_list.iter (fun s ->
      match Hashtbl.find_opt tbl s.symbol with
      | None -> Hashtbl.replace tbl s.symbol s; Ok ()
      | Some i ->
          if Contracts.canonical i.spec = Contracts.canonical s.spec then Ok ()
          else
            let loc = s.spec.loc in
            error_at loc "contract for %s conflicts with inline %s (%s vs %s)"
              s.symbol (origin_string i.origin)
              (Contracts.canonical i.spec) (Contracts.canonical s.spec)) sidecar
  in
  let seen = Hashtbl.create 16 in
  List.filter_map (fun e ->
    if Hashtbl.mem seen e.symbol then None
    else begin
      Hashtbl.add seen e.symbol ();
      Hashtbl.find_opt tbl e.symbol
    end) (inline @ sidecar)

let merge a b =
  let tbl = Hashtbl.create (List.length a + List.length b) in
  List.iter (fun e -> Hashtbl.replace tbl e.symbol e) a;
  List.iter (fun e -> Hashtbl.replace tbl e.symbol e) b;
  Hashtbl.fold (fun _ v acc -> v :: acc) tbl []
  |> List.sort (fun x y -> String.compare x.symbol y.symbol)

let capability_imports store =
  List.concat_map (fun e ->
    match e.body_caps with
    | None -> []
    | Some summary ->
        let names = e.symbol :: e.aliases in
        List.map (fun canonical -> canonical, e.symbol, summary) names) store

let resource_imports store add =
  List.iter (fun e ->
    match Resource_analysis.signature_of_contract e.spec, e.resource_proof with
    | Some signature, Some proof ->
        List.iter (fun canonical -> add ~canonical ~cmi:e.cmi ~proof signature)
          (e.symbol :: e.aliases)
    | _ -> ()) store

let verify_entry_against_bodies ~package cap_results resources bodies e =
  let spec = e.spec in
  let target_mods = e.symbol :: e.aliases in
  let cap_summary = List.find_map (Capability_analysis.find cap_results) target_mods in
  let used_sym = List.find_opt (fun s -> Capability_analysis.find cap_results s <> None) target_mods in
  let native_calls = match used_sym with
    | Some s -> Capability_analysis.native_externals cap_results s
    | None -> []
  in
  let needs_evidence, body_caps, extra_assumptions =
    match spec.needs, cap_summary with
    | None, _ -> e.needs_evidence, cap_summary, Option.fold ~none:[] ~some:(fun s -> s.Capability_analysis.assumptions) cap_summary
    | Some { caps = allowed; _ }, None ->
        Some (Unsupported ("missing implementation for " ^ e.symbol)), None, []
    | Some { caps = allowed; _ }, Some s ->
        let forbidden = List.filter (fun (c, _) -> not (List.mem c allowed)) s.capabilities in
        if forbidden <> [] then
          let msg =
            List.map (fun (c, p) ->
              let tag = "+" ^ Contracts.capability_name c in
              if p = [] then tag else tag ^ " via " ^ Capability_analysis.format_path p) forbidden
            |> String.concat "; "
          in
          Some (Unsupported ("conflict: " ^ msg)), Some s, s.assumptions
        else if s.unknowns <> [] then
          let msg =
            List.map (fun (u : Capability_analysis.unknown_edge) ->
              if u.path = [] then u.reason else u.reason ^ " via " ^ Capability_analysis.format_path u.path) s.unknowns
            |> String.concat "; "
          in
          Some (Unsupported ("unresolved: " ^ msg)), Some s, s.assumptions
        else if s.assumptions <> [] then
          Some (Assumed (String.concat "; " s.assumptions)), Some s, s.assumptions
        else if native_calls <> [] then
          let assumption =
            Printf.sprintf "%s %s (%s -> native %s)" package e.symbol
              (origin_string e.origin) (String.concat ", " native_calls)
          in
          Some (Assumed assumption), Some { s with assumptions = [assumption] }, [assumption]
        else
          Some Proved, Some s, []
  in
  let value_proof = Hashtbl.find_opt bodies e.symbol in
  let value_evidence = match e.value_evidence, value_proof with
    | None, _ -> None
    | Some _, None -> Some (Unsupported ("missing implementation for " ^ e.symbol))
    | Some _, Some (Proof_check.External assumption) -> Some (Assumed assumption)
    | Some _, Some (Bodies {native=Error (_, reason); _}) -> Some (Unsupported reason)
    | Some _, Some (Bodies {native=Ok _; _}) -> Some Declared
  in
  let resource_proof = Option.map (fun _ ->
    match List.find_map (Resource_analysis.find resources) target_mods with
    | Some r -> r
    | None -> Resource_analysis.{ status="unsupported"; paths=[]; assumptions=[];
        reason="missing resource implementation for " ^ e.symbol })
      (Resource_analysis.signature_of_contract spec) in
  let value_assumptions = match value_evidence with Some (Assumed reason) -> [reason] | _ -> [] in
  let resource_assumptions = match resource_proof with Some r -> r.assumptions | None -> [] in
  let assumptions = List.sort_uniq String.compare
      (extra_assumptions @ value_assumptions @ resource_assumptions) in
  { e with needs_evidence; value_evidence; value_proof; resource_proof; body_caps; assumptions }

(* Only a declared native primitive has an explicit external boundary.
   A failed proof, a missing body, or unsupported OCaml is not an axiom. *)
let imported_values ~resolve (impl : Typedtree.implementation) e =
  let lower bits = Proof_lower.checked ~resolve bits e.spec impl in
  let external_name =
    try
      Proof_lower.check_signature e.spec impl.signature;
      List.find_map (function
        | Types.Sig_value (id, {val_kind=Val_prim p; _}, Exported)
            when Ident.name id = e.spec.name && not (String.starts_with ~prefix:"%" p.prim_name) ->
            Some p.prim_name
        | _ -> None) impl.structure.str_type
    with Proof_ir.Unsupported _ -> None
  in
  match external_name with
  | Some name ->
      Proof_check.External (Printf.sprintf "%s %s (%s -> native %s)"
        e.package e.symbol (origin_string e.origin) name)
  | None -> Proof_check.Bodies {native=lower 63; embedded=lower 31}

let load_package ~tools ~scope ~wrapping ~exports ?rewriter ?(imports = empty)
    ~package ~version ?pack_digest ?pack_dir ~cmi_dir ~sources () =
  let mli_files = List.filter (fun s -> Filename.check_suffix s ".mli") sources in
  let* inline = load_inline_only ~package ~wrapping ~exports ~cmi_dir ~mli_files in
  let* sidecar = match pack_dir, pack_digest with
    | Some dir, Some digest ->
        validate_sidecar ~stdlib_dir:tools.Pkg_toolchain.stdlib
          ~include_dirs:scope.Pkg_compile.visible ~hidden_include_dirs:scope.hidden
          ~wrapping ~exports ~package ~version ~pack_digest:digest ~pack_dir:dir ~cmi_dir
    | _ -> Ok []
  in
  let* combined = merge_entries inline sidecar in
  if combined = [] then Ok []
  else
    let cap = Capability_analysis.create () in
    List.iter (fun (canonical, display, summary) ->
      Capability_analysis.add_import cap ~canonical ~display summary) (capability_imports imports);
    let resources = Resource_analysis.create () in
    resource_imports imports (Resource_analysis.add_import resources);
    let declarations = List.filter_map (fun e ->
      Option.map (fun s -> e, s) (Resource_analysis.signature_of_contract e.spec)) combined in
    List.iter (fun (e, signature) ->
      List.iter (fun canonical -> Resource_analysis.add_signature resources ~canonical signature)
        (e.symbol :: e.aliases)) declarations;
    let bodies = Hashtbl.create 8 in
    let lookup name =
      match find combined name with
      | Some e -> Some (e.symbol, e.spec)
      | None ->
          match find imports name with
          | Some e when Frontend.matches_cmi ~symbol:name e.cmi -> Some (e.symbol, e.spec)
          | _ -> None
    in
    let implementation ~modname (impl : Typedtree.implementation) =
      (* Keep the two target encodings, not entire dependency typed trees
         or a verdict computed at the host width. *)
      if declarations <> [] then
        Resource_analysis.add_implementation resources ~modname impl.structure impl.signature;
      let resolve = Proof_lower.resolver ~modname ~lookup impl in
      List.iter (fun e ->
        let local = modname ^ "." ^ e.spec.name in
        if e.value_evidence <> None && (e.symbol = local || List.mem local e.aliases) then
          Hashtbl.replace bodies e.symbol (imported_values ~resolve impl e)) combined;
      Capability_analysis.add_implementation cap ~modname impl.structure impl.signature
    in
    let+ () =
      with_temp_dir "ocpkg-dep-check-" (fun directory ->
        Pkg_compile.inspect ~tools ~scope ~wrapping ~exports ?rewriter ~sources ~directory
          ~rewrite:Fun.id ~interface:(fun ~modname:_ _ -> ()) ~implementation ())
    in
    let cap_results = Capability_analysis.solve ~fingerprints:false cap in
    let resources = Resource_analysis.solve resources in
    List.map (verify_entry_against_bodies ~package cap_results resources bodies) combined

let entry_json e =
  let open Tool_json in
  object_ [
    "symbol", string e.symbol;
    "package", string e.package;
    "origin", string (origin_string e.origin);
    "contract", string (Contracts.canonical e.spec);
    "needs_evidence", Option.fold ~none:"null" ~some:(fun ev -> string (evidence_string ev)) e.needs_evidence;
    "value_evidence", Option.fold ~none:"null" ~some:(fun ev -> string (evidence_string ev)) e.value_evidence;
    "resource_evidence", Option.fold ~none:"null"
      ~some:(fun r -> string r.Resource_analysis.status) e.resource_proof;
    "capabilities", Option.fold ~none:"null" ~some:Capability_analysis.summary_json e.body_caps;
    "assumptions", list string e.assumptions;
  ]

let import store check =
  List.iter (fun (canonical, display, summary) ->
    Proof_check.import_capability check ~canonical ~display summary)
    (capability_imports store);
  resource_imports store (Proof_check.import_resource check);
  List.iter (fun (e : entry) ->
    if e.value_evidence <> None then begin
      let evidence = match e.value_proof with
        | Some proof -> proof
        | None ->
            let missing = Error (e.spec.loc, "missing implementation for " ^ e.symbol) in
            Proof_check.Bodies {native=missing; embedded=missing} in
      Proof_check.import_value check ~symbol:e.symbol ~aliases:e.aliases ~cmi:e.cmi e.spec evidence
    end)
    (entries store)
