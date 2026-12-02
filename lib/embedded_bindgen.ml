(* Typed C11 header + shim generator for the embedded OCaml backend. *)

type generated = {
  header : string;
  shim_c : string;
  exported_symbols : string list;
}

type record_field = {
  rf_name : string;
  rf_type : c_type;
}

and record_info = {
  ri_cname : string;
  ri_fields : record_field list;
}

and variant_ctor = {
  vc_name : string;
  vc_tag : int;
  vc_args : c_type list;
}

and variant_info = {
  vi_cname : string;
  vi_const_only : bool;
  vi_ctors : variant_ctor list;
}

and c_type =
  | CT_unit
  | CT_int
  | CT_bool
  | CT_char
  | CT_bytes
  | CT_int_array
  | CT_option of c_type
  | CT_tuple of c_type list
  | CT_record of record_info
  | CT_variant of variant_info
  | CT_opaque of string

type exported_fn = {
  ef_name : string;
  ef_params : c_type list;
  ef_ret : c_type;
  ef_slots : int option;
}

let sanitize_c s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c ->
    if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
       (c >= '0' && c <= '9') || c = '_'
    then Buffer.add_char b c
    else Buffer.add_char b '_') s;
  let r = Buffer.contents b in
  if r = "" then "_" else r

let embedded_fragment identifier =
  let out = Buffer.create (String.length identifier) in
  String.iter (function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' as c -> Buffer.add_char out c
    | c -> Printf.bprintf out "_%02x" (Char.code c)) identifier;
  Buffer.contents out

let low_level_symbol modname val_name =
  "ocamlcc_embedded_" ^ embedded_fragment modname ^ "_" ^ embedded_fragment val_name

let rec type_slug = function
  | CT_unit -> "unit"
  | CT_int -> "int32"
  | CT_bool -> "bool"
  | CT_char -> "char"
  | CT_bytes -> "bytes"
  | CT_int_array -> "int_array"
  | CT_option t -> "opt_" ^ type_slug t
  | CT_tuple ts -> "tuple_" ^ String.concat "_" (List.map type_slug ts)
  | CT_record r -> r.ri_cname
  | CT_variant v -> v.vi_cname
  | CT_opaque s -> s

let c_type_name ~mod_prefix = function
  | CT_unit -> "void"
  | CT_int -> "int32_t"
  | CT_bool -> "bool"
  | CT_char -> "uint8_t"
  | CT_bytes -> "ocamlcc_embedded_bytes_view"
  | CT_int_array -> "ocamlcc_embedded_int_array_view"
  | CT_option t -> mod_prefix ^ "_opt_" ^ type_slug t
  | CT_tuple ts -> mod_prefix ^ "_tuple_" ^ String.concat "_" (List.map type_slug ts)
  | CT_record r -> r.ri_cname
  | CT_variant v -> v.vi_cname
  | CT_opaque s -> s

let c_out_type_name ~mod_prefix = function
  | CT_bytes -> "ocamlcc_embedded_bytes_buf"
  | CT_int_array -> "ocamlcc_embedded_int_array_buf"
  | t -> c_type_name ~mod_prefix t

let rec slots_for_input = function
  | CT_unit | CT_int | CT_bool | CT_char | CT_opaque _ -> 0
  | CT_bytes | CT_int_array -> 1
  | CT_option t -> 1 + slots_for_input t
  | CT_tuple ts -> 1 + List.fold_left (fun acc t -> acc + slots_for_input t) 0 ts
  | CT_record r ->
      1 + List.fold_left (fun acc f -> acc + slots_for_input f.rf_type) 0 r.ri_fields
  | CT_variant v ->
      if v.vi_const_only then 0
      else
        List.fold_left (fun acc c ->
          let n =
            match c.vc_args with
            | [] -> 0
            | args -> 1 + List.fold_left (fun a t -> a + slots_for_input t) 0 args
          in
          max acc n) 0 v.vi_ctors

let rec slots_for_output = function
  | CT_unit | CT_int | CT_bool | CT_char -> 0
  | CT_opaque _ | CT_bytes | CT_int_array -> 1
  | CT_option t -> 1 + slots_for_output t
  | CT_tuple ts -> 1 + List.fold_left (fun acc t -> acc + slots_for_output t) 0 ts
  | CT_record r ->
      1 + List.fold_left (fun acc f -> acc + slots_for_output f.rf_type) 0 r.ri_fields
  | CT_variant v ->
      if v.vi_const_only then 0
      else
        List.fold_left (fun acc c ->
          let n =
            match c.vc_args with
            | [] -> 0
            | args -> 1 + List.fold_left (fun a t -> a + slots_for_output t) 0 args
          in
          max acc n) 0 v.vi_ctors

let is_state_transition ef =
  match ef.ef_params, ef.ef_ret with
  | CT_opaque h :: _, CT_opaque h' when String.equal h h' -> Some (h, None)
  | CT_opaque h :: _, CT_tuple (CT_opaque h' :: rest)
    when String.equal h h' && rest <> [] ->
      let extra = match rest with [ single ] -> single | many -> CT_tuple many in
      Some (h, Some extra)
  | _ -> None

let default_slots ef =
  let in_slots = List.fold_left (fun acc t -> acc + slots_for_input t) 0 ef.ef_params in
  match is_state_transition ef with
  | Some (_, None) -> in_slots + 1
  | Some (_, Some extra) -> in_slots + 1 + slots_for_output extra
  | None -> in_slots + slots_for_output ef.ef_ret

let extract_slots_attr (attrs : Parsetree.attributes) =
  List.find_map (fun (a : Parsetree.attribute) ->
    if String.equal a.attr_name.txt "embedded.slots" then
      match a.attr_payload with
      | Parsetree.PStr
          [ { pstr_desc =
                Parsetree.Pstr_eval
                  ({ pexp_desc = Parsetree.Pexp_constant { pconst_desc = Parsetree.Pconst_integer (s, None); _ }; _ }, _);
              _ } ] ->
          (match int_of_string_opt s with
          | Some n when n >= 0 -> Some n
          | _ -> failwith "embedded.slots attribute expects a non-negative integer")
      | _ -> failwith "embedded.slots attribute expects an integer literal"
    else None) attrs

let convert_type ~mod_prefix env ty =
  let seen = Hashtbl.create 16 in
  let decls = ref [] in
  let add_decl key ct =
    if not (Hashtbl.mem seen key) then begin
      Hashtbl.add seen key ();
      decls := ct :: !decls
    end
  in
  let rec go ty =
    let ty = Ctype.expand_head env ty in
    match Types.get_desc ty with
    | Types.Tpoly (inner, _) -> go inner
    | Types.Tconstr (path, args, _) -> (
        if Path.same path Predef.path_unit && args = [] then CT_unit
        else if Path.same path Predef.path_int && args = [] then CT_int
        else if Path.same path Predef.path_bool && args = [] then CT_bool
        else if Path.same path Predef.path_char && args = [] then CT_char
        else if (Path.same path Predef.path_string || Path.same path Predef.path_bytes) && args = [] then
          CT_bytes
        else if Path.same path Predef.path_array then (
          match args with
          | [ inner ] ->
              (match go inner with
              | CT_int -> CT_int_array
              | _ -> failwith "embedded bindgen only supports int array")
          | _ -> failwith "invalid array type in embedded bindgen")
        else if Path.same path Predef.path_option then (
          match args with
          | [ inner ] ->
              let t = go inner in
              let ct = CT_option t in
              add_decl ("opt:" ^ type_slug t) ct;
              ct
          | _ -> failwith "invalid option type in embedded bindgen")
        else if args = [] then (
            let cname = mod_prefix ^ "_" ^ sanitize_c (Path.last path) in
            match Env.find_type path env with
            | { type_kind = Type_record (labels, _); _ } ->
                let fields = List.map (fun (ld : Types.label_declaration) ->
                  { rf_name = sanitize_c (Ident.name ld.ld_id);
                    rf_type = go ld.ld_type }) labels in
                let ct = CT_record { ri_cname = cname; ri_fields = fields } in
                add_decl ("rec:" ^ cname) ct;
                ct
            | { type_kind = Type_variant (cstrs, _); _ } ->
                let const_idx = ref 0 and block_idx = ref 0 in
                let ctors = List.map (fun (cd : Types.constructor_declaration) ->
                  let arg_tys =
                    match cd.cd_args with
                    | Types.Cstr_tuple args -> List.map go args
                    | Types.Cstr_record _ ->
                        failwith "inline records in variants are not supported in embedded bindgen"
                  in
                  let tag =
                    if arg_tys = [] then (let t = !const_idx in incr const_idx; t)
                    else (let t = !block_idx in incr block_idx; t)
                  in
                  { vc_name = sanitize_c (Ident.name cd.cd_id); vc_tag = tag; vc_args = arg_tys })
                  cstrs
                in
                let const_only = List.for_all (fun c -> c.vc_args = []) ctors in
                let ct = CT_variant { vi_cname = cname; vi_const_only = const_only; vi_ctors = ctors } in
                add_decl ("var:" ^ cname) ct;
                ct
            | { type_kind = Type_abstract _; _ } ->
                let ct = CT_opaque cname in
                add_decl ("opq:" ^ cname) ct;
                ct
            | _ -> failwith ("unsupported type in embedded bindgen: " ^ Path.name path))
        else failwith ("unsupported type constructor in embedded bindgen: " ^ Path.name path))
    | Types.Ttuple ts ->
        let elems = List.map (fun (_, t) -> go t) ts in
        let ct = CT_tuple elems in
        add_decl ("tup:" ^ type_slug ct) ct;
        ct
    | _ ->
        let desc = Format.asprintf "%a" Printtyp.type_expr ty in
        failwith ("unsupported type in embedded bindgen: " ^ desc)
  in
  let rec split_arrow ty =
    let ty = Ctype.expand_head env ty in
    match Types.get_desc ty with
    | Types.Tpoly (inner, _) -> split_arrow inner
    | Types.Tarrow (_, lhs, rhs, _) ->
        let params, ret = split_arrow rhs in
        lhs :: params, ret
    | _ -> [], ty
  in
  let params_ty, ret_ty = split_arrow ty in
  if params_ty = [] then failwith "embedded bindgen only supports function values";
  let params = List.map go params_ty in
  let ret = go ret_ty in
  params, ret, List.rev !decls

let emit_decl ~mod_prefix buf =
  let p fmt = Printf.bprintf buf fmt in
  function
  | CT_opaque cname ->
      p "typedef struct %s_s *%s;\n" cname cname;
      p "void %s_destroy(%s *handle);\n\n" cname cname
  | CT_record r ->
      p "typedef struct {\n";
      List.iter (fun f ->
        p "    %s %s;\n" (c_type_name ~mod_prefix f.rf_type) f.rf_name) r.ri_fields;
      p "} %s;\n\n" r.ri_cname
  | CT_option t ->
      let cname = c_type_name ~mod_prefix (CT_option t) in
      p "typedef struct {\n";
      p "    bool is_some;\n";
      (match t with
      | CT_unit -> ()
      | _ -> p "    %s value;\n" (c_type_name ~mod_prefix t));
      p "} %s;\n\n" cname
  | CT_tuple ts ->
      let cname = c_type_name ~mod_prefix (CT_tuple ts) in
      p "typedef struct {\n";
      List.iteri (fun i t ->
        p "    %s f%d;\n" (c_type_name ~mod_prefix t) i) ts;
      p "} %s;\n\n" cname
  | CT_variant v ->
      if v.vi_const_only then begin
        p "typedef enum {\n";
        List.iter (fun c ->
          p "    %s_%s = %d,\n" (String.uppercase_ascii v.vi_cname) c.vc_name c.vc_tag)
          v.vi_ctors;
        p "} %s;\n\n" v.vi_cname
      end else begin
        p "typedef enum {\n";
        List.iteri (fun i c ->
          p "    %s_TAG_%s = %d,\n" (String.uppercase_ascii v.vi_cname) c.vc_name i)
          v.vi_ctors;
        p "} %s_tag;\n" v.vi_cname;
        p "typedef struct {\n";
        p "    %s_tag tag;\n" v.vi_cname;
        p "    union {\n";
        List.iter (fun c ->
          if c.vc_args <> [] then begin
            p "        struct {\n";
            List.iteri (fun i t ->
              p "            %s f%d;\n" (c_type_name ~mod_prefix t) i) c.vc_args;
            p "        } %s;\n" c.vc_name
          end) v.vi_ctors;
        p "    } payload;\n";
        p "} %s;\n\n" v.vi_cname
      end
  | CT_unit | CT_int | CT_bool | CT_char | CT_bytes | CT_int_array -> ()

let fn_signature ~mod_prefix ef =
  let cname = mod_prefix ^ "_" ^ sanitize_c ef.ef_name in
  let args =
    match is_state_transition ef with
    | Some (h, extra_opt) ->
        let rest_params = List.tl ef.ef_params in
        let c_rest = List.mapi (fun i t ->
          Printf.sprintf "%s arg%d" (c_type_name ~mod_prefix t) (i + 1)) rest_params in
        let out_param = match extra_opt with
          | None | Some CT_unit -> []
          | Some extra -> [ Printf.sprintf "%s *out" (c_out_type_name ~mod_prefix extra) ]
        in
        (Printf.sprintf "%s *handle" h) :: (c_rest @ out_param)
    | None ->
        let c_params =
          match ef.ef_params with
          | [ CT_unit ] -> []
          | ps ->
              List.mapi (fun i t ->
                Printf.sprintf "%s arg%d" (c_type_name ~mod_prefix t) i) ps
        in
        let out_param =
          match ef.ef_ret with
          | CT_unit -> []
          | t -> [ Printf.sprintf "%s *out" (c_out_type_name ~mod_prefix t) ]
        in
        c_params @ out_param
  in
  let params_str = if args = [] then "void" else String.concat ", " args in
  Printf.sprintf "ocamlcc_embedded_status %s(%s)" cname params_str

let emit_validate_input buf expr ct =
  let p fmt = Printf.bprintf buf fmt in
  let rec go expr = function
    | CT_unit | CT_bool | CT_char -> ()
    | CT_int ->
        p "    if (!ocamlcc_embedded_fits_int(%s)) return OCAMLCC_EMBEDDED_ERR_RANGE;\n" expr
    | CT_bytes ->
        p "    if (%s.len > 0 && %s.data == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n" expr expr;
        p "    if (%s.len > OCAMLCC_EMBEDDED_MAX_BYTES) return OCAMLCC_EMBEDDED_ERR_RANGE;\n" expr
    | CT_int_array ->
        p "    if (%s.len > 0 && %s.data == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n" expr expr;
        p "    if (%s.len > OCAMLCC_EMBEDDED_MAX_FIELDS) return OCAMLCC_EMBEDDED_ERR_RANGE;\n" expr;
        p "    for (uint32_t _ai = 0; _ai < %s.len; ++_ai) {\n" expr;
        p "        if (!ocamlcc_embedded_fits_int(%s.data[_ai])) return OCAMLCC_EMBEDDED_ERR_RANGE;\n" expr;
        p "    }\n"
    | CT_opaque _ ->
        p "    if (%s == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n" expr
    | CT_option t ->
        p "    if (%s.is_some) {\n" expr;
        (match t with CT_unit -> () | _ -> go (expr ^ ".value") t);
        p "    }\n"
    | CT_tuple ts ->
        List.iteri (fun i t -> go (Printf.sprintf "%s.f%d" expr i) t) ts
    | CT_record r ->
        List.iter (fun f -> go (Printf.sprintf "%s.%s" expr f.rf_name) f.rf_type) r.ri_fields
    | CT_variant v ->
        if not v.vi_const_only then begin
          p "    switch (%s.tag) {\n" expr;
          List.iter (fun c ->
            p "    case %s_TAG_%s:\n" (String.uppercase_ascii v.vi_cname) c.vc_name;
            List.iteri (fun i t ->
              go (Printf.sprintf "%s.payload.%s.f%d" expr c.vc_name i) t) c.vc_args;
            p "        break;\n") v.vi_ctors;
          p "    default: return OCAMLCC_EMBEDDED_ERR_RANGE;\n";
          p "    }\n"
        end
  in
  go expr ct

let emit_to_ocaml buf fresh expr ct =
  let p fmt = Printf.bprintf buf fmt in
  let rec go expr = function
    | CT_unit -> "ocamlcc_embedded_int(0)"
    | CT_int -> Printf.sprintf "ocamlcc_embedded_int((uint32_t)%s)" expr
    | CT_bool -> Printf.sprintf "ocamlcc_embedded_int(%s ? 1u : 0u)" expr
    | CT_char -> Printf.sprintf "ocamlcc_embedded_int((uint32_t)%s)" expr
    | CT_bytes ->
        let v = fresh "bytes" in
        p "    ocamlcc_embedded_value %s = ocamlcc_embedded_bytes_of_slice(%s.data, %s.len);\n"
          v expr expr;
        v
    | CT_int_array ->
        let v = fresh "arr" in
        p "    ocamlcc_embedded_value %s = ocamlcc_embedded_int_array_of_slice(%s.data, %s.len);\n"
          v expr expr;
        v
    | CT_opaque _ ->
        let v = fresh "h" in
        p "    ocamlcc_embedded_value %s = (ocamlcc_embedded_value)%s;\n" v expr;
        p "    ocamlcc_embedded_retain(%s);\n" v;
        v
    | CT_option t ->
        let v = fresh "opt" in
        p "    ocamlcc_embedded_value %s = ocamlcc_embedded_int(0);\n" v;
        p "    if (%s.is_some) {\n" expr;
        let inner = match t with
          | CT_unit -> "ocamlcc_embedded_int(0)"
          | _ -> go (expr ^ ".value") t
        in
        p "        ocamlcc_embedded_value _f = %s;\n" inner;
        p "        %s = ocamlcc_embedded_block(1, &_f);\n" v;
        p "    }\n";
        v
    | CT_tuple ts ->
        let vals = List.mapi (fun i t -> go (Printf.sprintf "%s.f%d" expr i) t) ts in
        let v = fresh "tup" in
        p "    ocamlcc_embedded_value %s = ocamlcc_embedded_block(%d, (const ocamlcc_embedded_value[]){%s});\n"
          v (List.length vals) (String.concat ", " vals);
        v
    | CT_record r ->
        let vals = List.map (fun f -> go (Printf.sprintf "%s.%s" expr f.rf_name) f.rf_type) r.ri_fields in
        let v = fresh "rec" in
        p "    ocamlcc_embedded_value %s = ocamlcc_embedded_block(%d, (const ocamlcc_embedded_value[]){%s});\n"
          v (List.length vals) (String.concat ", " vals);
        v
    | CT_variant v ->
        if v.vi_const_only then
          Printf.sprintf "ocamlcc_embedded_int((uint32_t)%s)" expr
        else begin
          let dst = fresh "var" in
          p "    ocamlcc_embedded_value %s = ocamlcc_embedded_int(0);\n" dst;
          p "    switch (%s.tag) {\n" expr;
          List.iter (fun c ->
            p "    case %s_TAG_%s: {\n" (String.uppercase_ascii v.vi_cname) c.vc_name;
            (match c.vc_args with
            | [] -> p "        %s = ocamlcc_embedded_int(%du);\n" dst c.vc_tag
            | args ->
                let vals = List.mapi (fun i t ->
                  go (Printf.sprintf "%s.payload.%s.f%d" expr c.vc_name i) t) args in
                p "        %s = ocamlcc_embedded_block_tagged(%d, %d, (const ocamlcc_embedded_value[]){%s});\n"
                  dst c.vc_tag (List.length vals) (String.concat ", " vals));
            p "        break;\n    }\n") v.vi_ctors;
          p "    }\n";
          dst
        end
  in
  go expr ct

let emit_from_ocaml ~mod_prefix ~cleanup buf fresh val_expr dst_expr ct =
  let p fmt = Printf.bprintf buf fmt in
  let rec go v dst = function
    | CT_unit -> ()
    | CT_int -> p "    %s = ocamlcc_embedded_to_int(%s);\n" dst v
    | CT_bool -> p "    %s = ocamlcc_embedded_to_int(%s) != 0;\n" dst v
    | CT_char -> p "    %s = (uint8_t)ocamlcc_embedded_to_int(%s);\n" dst v
    | CT_bytes ->
        let st = fresh "st" in
        p "    ocamlcc_embedded_status %s = ocamlcc_embedded_bytes_copy_out(%s, &(%s));\n" st v dst;
        p "    if (%s != OCAMLCC_EMBEDDED_OK) { %s return %s; }\n" st cleanup st
    | CT_int_array ->
        let st = fresh "st" in
        p "    ocamlcc_embedded_status %s = ocamlcc_embedded_int_array_copy_out(%s, &(%s));\n" st v dst;
        p "    if (%s != OCAMLCC_EMBEDDED_OK) { %s return %s; }\n" st cleanup st
    | CT_opaque cname ->
        p "    ocamlcc_embedded_retain(%s);\n" v;
        p "    %s = (%s)%s;\n" dst cname v
    | CT_option t ->
        p "    if ((%s & 1u) != 0) {\n" v;
        p "        %s.is_some = false;\n" dst;
        p "    } else {\n";
        p "        %s.is_some = true;\n" dst;
        (match t with
        | CT_unit -> ()
        | _ ->
            let f = fresh "optf" in
            p "        ocamlcc_embedded_value %s = ocamlcc_embedded_field(%s, 0);\n" f v;
            go f (dst ^ ".value") t);
        p "    }\n"
    | CT_tuple ts ->
        List.iteri (fun i t ->
          let f = fresh "tupf" in
          p "    ocamlcc_embedded_value %s = ocamlcc_embedded_field(%s, %d);\n" f v i;
          go f (Printf.sprintf "%s.f%d" dst i) t) ts
    | CT_record r ->
        List.iteri (fun i f ->
          let fv = fresh "recf" in
          p "    ocamlcc_embedded_value %s = ocamlcc_embedded_field(%s, %d);\n" fv v i;
          go fv (Printf.sprintf "%s.%s" dst f.rf_name) f.rf_type) r.ri_fields
    | CT_variant vi ->
        if vi.vi_const_only then
          p "    %s = (%s)ocamlcc_embedded_to_int(%s);\n" dst (c_type_name ~mod_prefix (CT_variant vi)) v
        else begin
          let consts = List.filter (fun c -> c.vc_args = []) vi.vi_ctors in
          let blocks = List.filter (fun c -> c.vc_args <> []) vi.vi_ctors in
          p "    if ((%s & 1u) != 0) {\n" v;
          p "        switch (ocamlcc_embedded_to_int(%s)) {\n" v;
          List.iter (fun c ->
            p "        case %d: %s.tag = %s_TAG_%s; break;\n"
              c.vc_tag dst (String.uppercase_ascii vi.vi_cname) c.vc_name) consts;
          p "        default: __builtin_trap();\n";
          p "        }\n";
          p "    } else {\n";
          p "        switch (ocamlcc_embedded_tag(%s)) {\n" v;
          List.iter (fun c ->
            p "        case %d: {\n" c.vc_tag;
            p "            %s.tag = %s_TAG_%s;\n" dst (String.uppercase_ascii vi.vi_cname) c.vc_name;
            List.iteri (fun i t ->
              let fv = fresh "vf" in
              p "            ocamlcc_embedded_value %s = ocamlcc_embedded_field(%s, %d);\n" fv v i;
              go fv (Printf.sprintf "%s.payload.%s.f%d" dst c.vc_name i) t) c.vc_args;
            p "            break;\n        }\n") blocks;
          p "        default: __builtin_trap();\n";
          p "        }\n";
          p "    }\n"
        end
  in
  go val_expr dst_expr ct

let generate ?ast ?(include_dirs = []) ?header_include ?generated_header ~filename ~modname source =
  let mod_prefix = sanitize_c (String.uncapitalize_ascii modname) in
  let guard = String.uppercase_ascii mod_prefix ^ "_EMBEDDED_H" in
  let hdr_inc = Option.value ~default:(mod_prefix ^ ".h") header_include in
  let gen_inc = Option.value ~default:(mod_prefix ^ "_generated.h") generated_header in
  match
    Frontend.with_typed_interface ?ast ~include_dirs ~nopervasives:true ~nostdlib:true
      ~filename source (fun tsig env ->
        try
          let all_decls = ref [] in
          let seen_decl = Hashtbl.create 16 in
          let add_decl ct =
            let k = c_type_name ~mod_prefix ct in
            if not (Hashtbl.mem seen_decl k) then begin
              Hashtbl.add seen_decl k ();
              all_decls := ct :: !all_decls
            end
          in
          let fns = ref [] in
          List.iter (fun (item : Typedtree.signature_item) ->
            match item.sig_desc with
            | Typedtree.Tsig_value vd ->
                let name = Ident.name vd.val_id in
                let slots = extract_slots_attr vd.val_attributes in
                let params, ret, decls = convert_type ~mod_prefix env vd.val_val.val_type in
                List.iter add_decl decls;
                fns := { ef_name = name; ef_params = params; ef_ret = ret; ef_slots = slots } :: !fns
            | _ -> ()) tsig.sig_items;
          let decls = List.rev !all_decls in
          let fns = List.rev !fns in
          if fns = [] then failwith "embedded bindgen requires at least one exported function";

          (* Header *)
          let hbuf = Buffer.create 1024 in
          let hp fmt = Printf.bprintf hbuf fmt in
          hp "#ifndef %s\n#define %s\n\n" guard guard;
          hp "#include \"ocamlcc_embedded.h\"\n\n";
          hp "#ifdef __cplusplus\nextern \"C\" {\n#endif\n\n";
          List.iter (emit_decl ~mod_prefix hbuf) decls;
          List.iter (fun ef -> hp "%s;\n" (fn_signature ~mod_prefix ef)) fns;
          hp "\n#ifdef __cplusplus\n}\n#endif\n\n#endif\n";

          (* Shim *)
          let cbuf = Buffer.create 2048 in
          let cp fmt = Printf.bprintf cbuf fmt in
          cp "#include \"%s\"\n#include \"%s\"\n\n#include <stddef.h>\n\n" hdr_inc gen_inc;
          List.iter (function
            | CT_opaque cname ->
                cp "void %s_destroy(%s *handle)\n{\n" cname cname;
                cp "    if (handle != NULL && *handle != NULL) {\n";
                cp "        ocamlcc_embedded_value owned = (ocamlcc_embedded_value)*handle;\n";
                cp "        *handle = NULL;\n";
                cp "        ocamlcc_embedded_release(owned);\n";
                cp "    }\n}\n\n"
            | _ -> ()) decls;
          List.iter (fun ef ->
            let counter = ref 0 in
            let fresh pfx = let n = !counter in incr counter; Printf.sprintf "_%s_%d" pfx n in
            let slots = Option.value ~default:(default_slots ef) ef.ef_slots in
            let low_sym = low_level_symbol modname ef.ef_name in
            cp "%s\n{\n" (fn_signature ~mod_prefix ef);
            match is_state_transition ef with
            | Some (h, extra_opt) ->
                cp "    if (handle == NULL || *handle == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n";
                (match extra_opt with
                | None | Some CT_unit -> ()
                | Some _ -> cp "    if (out == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n");
                let rest_params = List.tl ef.ef_params in
                List.iteri (fun i t ->
                  emit_validate_input cbuf (Printf.sprintf "arg%d" (i + 1)) t) rest_params;
                if slots > 0 then
                  cp "    if (!ocamlcc_embedded_can_allocate(%du)) return OCAMLCC_EMBEDDED_ERR_CAPACITY;\n" slots;
                let rest_vals = List.mapi (fun i t ->
                  emit_to_ocaml cbuf fresh (Printf.sprintf "arg%d" (i + 1)) t) rest_params in
                let all_args = "(ocamlcc_embedded_value)*handle" :: rest_vals in
                cp "    ocamlcc_embedded_value _res = %s(%s);\n" low_sym (String.concat ", " all_args);
                (match extra_opt with
                | None ->
                    cp "    *handle = (%s)_res;\n" h
                | Some extra ->
                    cp "    ocamlcc_embedded_value _next = ocamlcc_embedded_field(_res, 0);\n";
                    cp "    ocamlcc_embedded_retain(_next);\n";
                    let cleanup = Printf.sprintf "ocamlcc_embedded_release(_res); *handle = (%s)_next;" h in
                    (match extra with
                    | CT_unit -> ()
                    | CT_tuple rest_ts ->
                        List.iteri (fun i t ->
                          let fv = fresh "outf" in
                          cp "    ocamlcc_embedded_value %s = ocamlcc_embedded_field(_res, %d);\n" fv (i + 1);
                          emit_from_ocaml ~mod_prefix ~cleanup cbuf fresh fv (Printf.sprintf "out->f%d" i) t)
                          rest_ts
                    | single ->
                        let fv = fresh "outv" in
                        cp "    ocamlcc_embedded_value %s = ocamlcc_embedded_field(_res, 1);\n" fv;
                        emit_from_ocaml ~mod_prefix ~cleanup cbuf fresh fv "(*out)" single);
                    cp "    ocamlcc_embedded_release(_res);\n";
                    cp "    *handle = (%s)_next;\n" h);
                cp "    return OCAMLCC_EMBEDDED_OK;\n}\n\n"
            | None ->
                (match ef.ef_ret with
                | CT_unit -> ()
                | CT_opaque _ ->
                    cp "    if (out == NULL || *out != NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n"
                | _ ->
                    cp "    if (out == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n");
                (match ef.ef_params with
                | [ CT_unit ] -> ()
                | ps ->
                    List.iteri (fun i t ->
                      emit_validate_input cbuf (Printf.sprintf "arg%d" i) t) ps);
                if slots > 0 then
                  cp "    if (!ocamlcc_embedded_can_allocate(%du)) return OCAMLCC_EMBEDDED_ERR_CAPACITY;\n" slots;
                let call_args =
                  match ef.ef_params with
                  | [ CT_unit ] -> [ "ocamlcc_embedded_int(0)" ]
                  | ps ->
                      List.mapi (fun i t ->
                        emit_to_ocaml cbuf fresh (Printf.sprintf "arg%d" i) t) ps
                in
                cp "    ocamlcc_embedded_value _res = %s(%s);\n" low_sym (String.concat ", " call_args);
                (match ef.ef_ret with
                | CT_unit ->
                    cp "    (void)_res;\n"
                | CT_opaque cname ->
                    cp "    *out = (%s)_res;\n" cname
                | ret ->
                    emit_from_ocaml ~mod_prefix ~cleanup:"ocamlcc_embedded_release(_res);"
                      cbuf fresh "_res" "(*out)" ret;
                    cp "    ocamlcc_embedded_release(_res);\n");
                cp "    return OCAMLCC_EMBEDDED_OK;\n}\n\n") fns;

          let decl_syms = List.filter_map (function
            | CT_opaque cname -> Some (cname ^ "_destroy")
            | _ -> None) decls in
          let fn_syms = List.map (fun ef -> mod_prefix ^ "_" ^ sanitize_c ef.ef_name) fns in
          Ok {
            header = Buffer.contents hbuf;
            shim_c = Buffer.contents cbuf;
            exported_symbols = decl_syms @ fn_syms;
          }
        with Failure msg -> Error msg)
  with
  | Error { msg } -> Error msg
  | Ok r -> r

let generate_file ?ast ?(include_dirs = []) ?header_include ?generated_header ~filename ~modname () =
  match (if Option.is_some ast then "" else Sys_util.read_file filename) with
  | exception Sys_error msg -> Error msg
  | source ->
      generate ?ast ~include_dirs ?header_include ?generated_header ~filename ~modname source
