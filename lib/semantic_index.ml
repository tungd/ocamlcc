module Names = Map.Make (String)
module Symbols = Set.Make (String)

type declaration = {
  symbol : string;
  kind : string;
  signature : string;
  location : Location.t;
  doc : string option;
}

type reference = { symbol : string; caller : string; location : Location.t }

let position (loc : Location.t) =
  let p = loc.loc_start in
  Printf.sprintf "%s:%d:%d" p.pos_fname p.pos_lnum (p.pos_cnum - p.pos_bol + 1)

module Hole = struct
  type t = {
    span : Location.t;
    expected : string;
    available : (string * string) list;
    candidates : string list;
  }

  let marker = "ocamlcc.typed_hole"

  (* The compiler infers the type of [assert false] from the surrounding
     expression. This AST is only for inspection and must never reach Lambda. *)
  let prepare structure =
    let open Ast_helper in
    let default = Ast_mapper.default_mapper in
    let expr mapper (e : Parsetree.expression) =
      match e.pexp_desc with
      | Pexp_extension ({txt = "hole"; loc}, PStr []) ->
          let attr = Attr.mk ~loc:e.pexp_loc {txt = marker; loc} (PStr []) in
          Exp.assert_ ~loc:e.pexp_loc ~attrs:(attr :: e.pexp_attributes)
            (Exp.construct ~loc {txt = Lident "false"; loc} None)
      | _ -> default.expr mapper e
    in
    let mapper = {default with expr} in
    mapper.structure mapper structure

  let inspect (e : Typedtree.expression) =
    let env = e.exp_env in
    let print ty = Format.asprintf "%a" Printtyp.type_expr ty in
    let fits ty = Ctype.is_moregeneral env ty e.exp_type in
    let value name path (d : Types.value_description) acc =
      match path with
      | Path.Pident _ when Path.same path (fst (Env.find_value_by_name (Lident name) env)) ->
          (name, d.val_type) :: acc
      | _ -> acc
    in
    let constructor (desc : Data_types.constructor_description) acc =
      if desc.cstr_private = Private || Option.is_some desc.cstr_inlined
         || not (fits desc.cstr_res) then acc else
      let name = desc.cstr_name in
      match desc.cstr_arity with
      | 0 -> name :: acc
      | 1 -> (name ^ " [%hole]") :: acc
      | count ->
          let args = List.init count (fun _ -> "[%hole]") in
          (name ^ " (" ^ String.concat ", " args ^ ")") :: acc
    in
    Printtyp.wrap_printing_env ~error:true env (fun () ->
      let locals = Env.fold_values value None env [] |> List.sort (fun (a, _) (b, _) -> String.compare a b) in
      let available = List.map (fun (name, ty) -> name, print ty) locals in
      let candidates = List.filter_map (fun (name, ty) -> if fits ty then Some name else None) locals in
      let candidates = Env.fold_constructors constructor None env candidates |> List.sort_uniq String.compare in
      {span=e.exp_loc; expected=print e.exp_type; available; candidates})

  let json hole =
    let open Tool_json in
    let binding (name, ty) = object_ ["name", string name; "type", string ty] in
    object_ ["location", location hole.span; "expected", string hole.expected;
             "available", list binding hole.available; "candidates", list string hole.candidates]

  let text hole =
    let bindings = List.map (fun (name, ty) -> "  " ^ name ^ " : " ^ ty) hole.available in
    String.concat "\n" ([position hole.span ^ " expected " ^ hole.expected] @ bindings @
      ["  candidates: " ^ String.concat ", " hole.candidates])
end

let prepare_holes = Hole.prepare

type effects = { raises : bool option; suspends : bool option }

type t = {
  mutable effects : effects Names.t;
  mutable capabilities : Capability_analysis.summary Names.t;
  mutable contracts : string Names.t;
  mutable holes : Hole.t list;
  mutable test_files : string list Names.t;
  mutable units : declaration list Names.t;
  mutable members : declaration Names.t;
  mutable aliases : Symbols.t Names.t;
  mutable definitions : Location.t Names.t;
  mutable uses : reference list Names.t;
}

let create () =
  { holes = []; test_files = Names.empty; units = Names.empty;
    effects = Names.empty; capabilities = Names.empty; contracts = Names.empty;
    members = Names.empty; aliases = Names.empty;
    definitions = Names.empty; uses = Names.empty }

let record_effects index ~symbol ~raises ~suspends =
  index.effects <- Names.add symbol { raises; suspends } index.effects

let record_capabilities index ~symbol summary =
  index.capabilities <- Names.add symbol summary index.capabilities

let record_contract index ~symbol clause =
  index.contracts <- Names.add symbol clause index.contracts

let effects index symbol = Names.find_opt symbol index.effects
let capabilities index symbol = Names.find_opt symbol index.capabilities
let contract index symbol = Names.find_opt symbol index.contracts

let documentation attrs =
  List.find_map (fun (attr : Parsetree.attribute) ->
    match attr.attr_name.txt, attr.attr_payload with
    | "ocaml.doc", PStr [{pstr_desc = Pstr_eval
        ({pexp_desc = Pexp_constant {pconst_desc = Pconst_string (text, _, _); _}; _}, _); _}] ->
        Some (String.trim text)
    | _ -> None) attrs

let item_info : Types.signature_item -> string * Parsetree.attributes = function
  | Sig_value (_, d, _) -> "value", d.val_attributes
  | Sig_type (_, d, _, _) -> "type", d.type_attributes
  | Sig_typext (_, d, Text_exception, _) -> "exception", d.ext_attributes
  | Sig_typext (_, d, _, _) -> "extension", d.ext_attributes
  | Sig_module (_, _, d, _, _) -> "module", d.md_attributes
  | Sig_modtype (_, d, _) -> "module_type", d.mtd_attributes
  | Sig_class (_, d, _, _) -> "class", d.cty_attributes
  | Sig_class_type (_, d, _, _) -> "class_type", d.clty_attributes

(* A record label and a value can share a name. Give members an
   owner-qualified identity, with a shorter spelling for unique names. *)
let iter_members visit = function
  | Types.Sig_type (_, decl, _, _) ->
      (match decl.type_kind with
       | Type_record (fields, _) ->
           List.iter (fun (d : Types.label_declaration) ->
             visit "label" d.ld_id d.ld_loc d.ld_attributes
               (fun () -> Format.asprintf "%a" Printtyp.label d)) fields
       | Type_variant (constructors, _) ->
           List.iter (fun (d : Types.constructor_declaration) ->
             visit "constructor" d.cd_id d.cd_loc d.cd_attributes
               (fun () -> Format.asprintf "%a" Printtyp.constructor d)) constructors
       | Type_abstract _ | Type_open | Type_external _ -> ())
  | _ -> ()

let public index ~modname env signature =
  let rec items prefix signature =
    List.concat_map (fun item ->
      if Types.item_visibility item = Hidden then [] else
      let _, id, location = Types.classify_signature_item item in
      let kind, attrs = item_info item in
      let symbol = prefix ^ "." ^ Ident.name id in
      let signature = Format.asprintf "%a" Printtyp.signature [item] in
      iter_members (fun kind id location attrs render ->
        let short = prefix ^ "." ^ Ident.name id in
        let symbol = symbol ^ "." ^ Ident.name id in
        let d = {symbol; kind; signature = render (); location; doc = documentation attrs} in
        index.members <- Names.add symbol d index.members;
        index.aliases <- Names.update short (fun names ->
          Some (Symbols.add symbol (Option.value ~default:Symbols.empty names))) index.aliases) item;
      let children = match item with
        | Sig_module (_, _, {md_type = Mty_signature nested; _}, _, _) -> items symbol nested
        | _ -> []
      in
      {symbol; kind; signature; location; doc = documentation attrs} :: children) signature
  in
  let surface = Printtyp.wrap_printing_env ~error:true env (fun () -> items modname signature) in
  index.units <- Names.add modname surface index.units

let collect index ~modname =
  let open Typedtree in
  let default = Tast_iterator.default_iterator in
  let rec visitor names prefix caller =
    let record location symbol =
      let add uses =
        Some ({symbol; caller; location} :: Option.value ~default:[] uses) in
      index.uses <- Names.update symbol add index.uses
    in
    let reference ?member location path =
      match Path.flatten path with
      | `Contains_apply -> ()
      | `Ok (id, parts) ->
          let root =
            if Ident.persistent id then Some (Ident.name id)
            else Ident.Map.find_opt id names in
          Option.iter (fun root ->
            let symbol = String.concat "." (root :: parts) in
            record location symbol;
            Option.iter (fun name -> record location (symbol ^ "." ^ name)) member) root
    in
    let constructor env loc (d : Data_types.constructor_description) =
      match d.cstr_tag with
      | Cstr_extension (path, _) -> reference loc (Env.normalize_value_path None env path)
      | _ -> reference ~member:d.cstr_name loc
               (Env.normalize_type_path None env (Data_types.cstr_res_type_path d))
    in
    let label env loc (d : Data_types.label_description) =
      reference ~member:d.lbl_name loc
        (Env.normalize_type_path None env (Data_types.lbl_res_type_path d))
    in
    let pat : type k. Tast_iterator.iterator -> k general_pattern -> unit = fun iter p ->
      (match p.pat_desc with
       | Tpat_construct (lid, d, _, _) -> constructor p.pat_env lid.loc d
       | Tpat_record (fields, _) ->
           List.iter (fun (lid, d, _) -> label p.pat_env lid.Location.loc d) fields
       | _ -> ());
      default.pat iter p
    in
    let expr iter e =
      if List.exists (fun attr -> attr.Parsetree.attr_name.txt = Hole.marker) e.exp_attributes then
        index.holes <- Hole.inspect e :: index.holes;
      (match e.exp_desc with
       | Texp_ident (path, lid, _) ->
           reference lid.loc (Env.normalize_value_path None e.exp_env path)
       | Texp_construct (lid, d, _) -> constructor e.exp_env lid.loc d
       | Texp_field (_, lid, d) | Texp_setfield (_, lid, d, _) | Texp_atomic_loc (_, lid, d) ->
           label e.exp_env lid.loc d
       | Texp_record {fields; _} ->
           Array.iter (function
             | d, Overridden (lid, _) -> label e.exp_env lid.loc d
             | _, Kept _ -> ()) fields
       | _ -> ());
      default.expr iter e
    in
    let typ iter t =
      (match t.ctyp_desc with
       | Ttyp_constr (path, lid, _) ->
           reference lid.loc (Env.normalize_type_path None t.ctyp_env path)
       | _ -> ());
      default.typ iter t
    in
    let module_expr iter m =
      (match m.mod_desc with
       | Tmod_ident (path, lid) ->
           reference lid.loc (Env.normalize_module_path None m.mod_env path)
       | _ -> ());
      default.module_expr iter m
    in
    let structure _ tree =
      let names = List.fold_left (fun names item ->
        let _, id, loc = Types.classify_signature_item item in
        let symbol = prefix ^ "." ^ Ident.name id in
        index.definitions <- Names.add symbol loc index.definitions;
        iter_members (fun _ id loc _ _ ->
          index.definitions <- Names.add (symbol ^ "." ^ Ident.name id) loc index.definitions) item;
        Ident.Map.add id symbol names) names tree.str_type in
      let iter = visitor names prefix caller in
      default.structure iter tree
    in
    let structure_item iter item =
      match item.str_desc with
      | Tstr_value (_, bindings) ->
          List.iter (fun binding ->
            let caller = match pat_bound_idents binding.vb_pat with
              | id :: _ -> prefix ^ "." ^ Ident.name id
              | [] -> prefix in
            default.value_binding (visitor names prefix caller) binding) bindings
      | _ -> default.structure_item iter item
    in
    let module_binding iter binding =
      let nested = match binding.mb_name.txt with
        | Some name -> let path = prefix ^ "." ^ name in visitor names path path
        | None -> iter in
      default.module_binding nested binding
    in
    {default with expr; pat; typ; module_expr; structure; structure_item; module_binding}
  in
  visitor Ident.Map.empty modname modname

let interface index ~modname (sg : Typedtree.signature) =
  public index ~modname sg.sig_final_env sg.sig_type;
  let iter = collect index ~modname in
  iter.signature iter sg

let implementation index ~modname (tree : Typedtree.structure) signature =
  public index ~modname tree.str_final_env signature;
  let iter = collect index ~modname in
  iter.structure iter tree

let references index symbol =
  match Names.find_opt symbol index.uses with Some refs -> List.rev refs | None -> []

let declarations index = Names.bindings index.units |> List.concat_map snd

let record_test index ~file ~name =
  index.test_files <- Names.update file (fun previous ->
    Some (name :: Option.value ~default:[] previous)) index.test_files

let same_file file target =
  file = target || String.ends_with ~suffix:("/" ^ target) file
  || String.ends_with ~suffix:("/" ^ file) target

type impact = { callers : string list; tests : string list }

let roots index target =
  if Filename.check_suffix target ".ml" || Filename.check_suffix target ".mli" then begin
    let matches (loc : Location.t) = same_file loc.loc_start.pos_fname target in
    let definitions = Names.fold (fun name loc set ->
      if matches loc then Symbols.add name set else set) index.definitions Symbols.empty in
    List.fold_left (fun set (d : declaration) ->
      if matches d.location then Symbols.add d.symbol set else set) definitions (declarations index)
  end else begin
    let initial = Symbols.singleton target in
    if Names.mem target index.units then
      Names.fold (fun name _ set ->
        if String.starts_with ~prefix:(target ^ ".") name then Symbols.add name set else set)
        index.uses initial
    else initial
  end

let impact index target =
  let seeds = roots index target in
  let register file tests =
    Names.fold (fun candidate names tests ->
      if same_file file candidate then List.fold_left (Fun.flip Symbols.add) tests names
      else tests) index.test_files tests in
  let rec walk seen tests = function
    | [] -> {callers = Symbols.elements (Symbols.diff seen seeds); tests = Symbols.elements tests}
    | symbol :: rest when Symbols.mem symbol seen -> walk seen tests rest
    | symbol :: rest ->
        let add (queue, tests) r =
          r.caller :: queue, register r.location.loc_start.pos_fname tests in
        let pending, tests = List.fold_left add (rest, tests) (references index symbol) in
        walk (Symbols.add symbol seen) tests pending
  in
  walk Symbols.empty Symbols.empty (Symbols.elements seeds)

let declaration_json (d : declaration) =
  let open Tool_json in
  object_ ["symbol", string d.symbol; "kind", string d.kind;
           "signature", string d.signature; "location", location d.location;
           "doc", Option.fold ~none:"null" ~some:string d.doc]

let reference_json (r : reference) =
  let open Tool_json in
  object_ ["symbol", string r.symbol; "caller", string r.caller; "location", location r.location]

let query index ?(compact = false) ~json command symbol =
  let open Result.Syntax in
  if command = "holes" then begin
    let matches (hole : Hole.t) =
      let file = hole.span.loc_start.pos_fname in
      symbol = "" || same_file file symbol in
    let holes = List.rev index.holes |> List.filter matches in
    if json then Ok Tool_json.(object_ ["holes", list Hole.json holes])
    else Ok (String.concat "\n" (List.map Hole.text holes))
  end else
  let* symbol = match Names.find_opt symbol index.aliases with
    | Some members when not (Names.mem symbol index.definitions) ->
        (match Symbols.elements members with
         | [member] -> Ok member
         | paths -> Error ("ambiguous member: " ^ String.concat ", " paths))
    | _ -> Ok symbol in
  let selected = match Names.find_opt symbol index.units with
    | Some ds -> List.filter (fun (d : declaration) ->
        String.rindex d.symbol '.' = String.length symbol) ds
    | None -> (match Names.find_opt symbol index.members with
        | Some d -> [d]
        | None -> List.filter (fun (d : declaration) -> d.symbol = symbol) (declarations index))
  in
  let text d = match command, d.doc with
    | ("doc" | "context"), Some doc -> d.signature ^ "\n" ^ doc
    | _ -> d.signature
  in
  let definition = match Names.find_opt symbol index.definitions, selected with
    | None, d :: _ -> Some d.location
    | loc, _ -> loc
  in
  let refs = references index symbol in
  let report fields lines =
    if json then Ok Tool_json.(object_ (("symbol", string symbol) :: fields))
    else Ok (String.concat "\n" lines)
  in
  let declarations = "declarations", Tool_json.list declaration_json selected in
  let location = "definition", Option.fold ~none:"null" ~some:Tool_json.location definition in
  let use_sites = "references", Tool_json.list reference_json refs in
  let callers = List.map (fun r -> position r.location ^ " " ^ r.caller) refs in
  let locations = List.map position (Option.to_list definition) in
  if command = "impact" && (definition <> None || Names.mem symbol index.units || refs <> []
      || (Filename.check_suffix symbol ".ml" || Filename.check_suffix symbol ".mli")
         && not (Symbols.is_empty (roots index symbol))) then begin
    let {callers; tests} = impact index symbol in
    let imp_summary =
      { Semantic_summary.symbol;
        fact = Printf.sprintf "%d affected callers, %d tests" (List.length callers) (List.length tests);
        status = "impact";
        location = definition;
        path = (match callers with c :: _ -> Some c | [] -> None);
        caller_count = List.length callers;
        test_count = List.length tests }
    in
    if compact && not json then Ok (Semantic_summary.format_compact imp_summary)
    else
      report Tool_json.["summary", Semantic_summary.to_json imp_summary;
                        "callers", list string callers; "tests", list string tests]
        (callers @ List.map (fun name -> "test " ^ name) tests)
  end else if definition = None && not (Names.mem symbol index.units) && refs = [] then
    Error ("unknown symbol: " ^ symbol)
  else match command with
  | "api" | "doc" -> report [declarations] (List.map text selected)
  | "definition" -> report [location] locations
  | "references" -> report [use_sites] callers
  | "context" ->
      let fact = function None -> "unknown" | Some true -> "may" | Some false -> "no" in
      let encode = Option.fold ~none:"null" ~some:string_of_bool in
      let effects, descriptions = match effects index symbol with
        | None -> "null", []
        | Some {raises; suspends} ->
            Tool_json.object_ ["raises", encode raises; "suspends", encode suspends],
            ["raises: " ^ fact raises; "suspends: " ^ fact suspends] in
      let caps_json, cap_lines, cap_fact, cap_path, cap_status = match capabilities index symbol with
        | None -> "null", [], "", None, "ok"
        | Some summary ->
            let p = match summary.capabilities with
              | (_, p) :: _ ->
                  if p = [] then None else Some (Capability_analysis.format_path p)
              | [] -> None
            in
            let st = if summary.unknowns = [] then "closed" else "incomplete" in
            Capability_analysis.summary_json summary,
            ["capabilities: " ^ Capability_analysis.format_summary summary],
            Capability_analysis.format_summary summary, p, st in
      let contract = contract index symbol in
      let imp = impact index symbol in
      let ctx_summary =
        let sig_text = match selected with d :: _ -> d.signature | [] -> "" in
        let joined_fact =
          List.filter ((<>) "") [sig_text; Option.value ~default:"" contract; cap_fact]
          |> String.concat " | "
        in
        { Semantic_summary.symbol;
          fact = joined_fact;
          status = cap_status;
          location = definition;
          path = cap_path;
          caller_count = List.length imp.callers;
          test_count = List.length imp.tests }
      in
      if compact && not json then Ok (Semantic_summary.format_compact ctx_summary)
      else
        report [declarations; location; use_sites; "effects", effects;
                "capabilities", caps_json;
                "contract", Option.fold ~none:"null" ~some:Tool_json.string contract;
                "summary", Semantic_summary.to_json ctx_summary]
          (List.map text selected @ Option.to_list contract @ descriptions @ cap_lines @ locations @ callers)
  | _ -> Error ("unknown query: " ^ command)
