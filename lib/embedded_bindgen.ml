(* Typed C11 header + shim generator for the embedded OCaml backend. *)

include Bindgen_interface.Output
module Field = Bindgen_interface.Field
open Field

type record_info = {
  ri_cname : string;
  ri_fields : c_type Field.t list;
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

let sanitize_c = Sys_util.c_identifier

let member expr field = expr ^ "." ^ field.rf_name

let payload expr ctor = expr ^ ".payload." ^ ctor.vc_name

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

let rec slots_for_type ~returning ty =
  let slots = slots_for_type ~returning in
  let sum_slots = List.fold_left (fun total ty -> total + slots ty) 0 in
  match ty with
  | CT_unit | CT_int | CT_bool | CT_char -> 0
  | CT_opaque _ -> if returning then 1 else 0
  | CT_bytes | CT_int_array -> 1
  | CT_option ty -> 1 + slots ty
  | CT_tuple types -> 1 + sum_slots types
  | CT_record { ri_fields; _ } ->
      List.fold_left (fun total field -> total + slots field.rf_type) 1 ri_fields
  | CT_variant { vi_ctors; _ } ->
      List.fold_left (fun current ctor ->
        match ctor.vc_args with
        | [] -> current
        | args -> max current (1 + sum_slots args)) 0 vi_ctors

module Call = struct
  type result = Return of c_type | Update of string * c_type option

  type t = {
    name : string;
    arguments : (string * c_type) list;
    result : result;
    slots : int;
  }

  let create ~name ~slots params ret =
    let result, params, first =
      match params, ret with
      | CT_opaque handle :: params, CT_opaque returned when handle = returned ->
          Update (handle, None), params, 1
      | CT_opaque handle :: params, CT_tuple (CT_opaque returned :: (payload :: _ as rest))
        when handle = returned ->
          let payload = match rest with [_] -> payload | _ -> CT_tuple rest in
          Update (handle, Some payload), params, 1
      | [ CT_unit ], _ -> Return ret, [], 0
      | _, _ -> Return ret, params, 0
    in
    let arguments = List.mapi (fun i ty -> Printf.sprintf "arg%d" (first + i), ty) params in
    let slots =
      match slots with
      | Some slots -> slots
      | None ->
          let input = List.fold_left (fun total ty -> total + slots_for_type ~returning:false ty) 0 params in
          let output = slots_for_type ~returning:true in
          input + match result with
          | Return ty -> output ty
          | Update (_, payload) -> 1 + Option.fold ~none:0 ~some:output payload
    in
    { name; arguments; result; slots }

  let output = function
    | Return CT_unit | Update (_, (None | Some CT_unit)) -> None
    | Return ty | Update (_, Some ty) -> Some ty

  let symbol ~mod_prefix call = mod_prefix ^ "_" ^ sanitize_c call.name
end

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

let convert_type ~mod_prefix ~declare env ty =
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
          | [inner] -> declare (CT_option (go inner))
          | _ -> failwith "invalid option type in embedded bindgen")
        else if args = [] then (
            let cname = mod_prefix ^ "_" ^ sanitize_c (Path.last path) in
            match Env.find_type path env with
            | { type_kind = Type_record (labels, _); _ } ->
                let fields = List.map (fun (ld : Types.label_declaration) ->
                  { rf_name = sanitize_c (Ident.name ld.ld_id);
                    rf_type = go ld.ld_type }) labels in
                declare (CT_record { ri_cname = cname; ri_fields = fields })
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
                declare (CT_variant { vi_cname = cname; vi_const_only = const_only; vi_ctors = ctors })
            | { type_kind = Type_abstract _; _ } -> declare (CT_opaque cname)
            | _ -> failwith ("unsupported type in embedded bindgen: " ^ Path.name path))
        else failwith ("unsupported type constructor in embedded bindgen: " ^ Path.name path))
    | Types.Ttuple ts -> declare (CT_tuple (List.map (fun (_, t) -> go t) ts))
    | _ ->
        let desc = Format.asprintf "%a" Printtyp.type_expr ty in
        failwith ("unsupported type in embedded bindgen: " ^ desc)
  in
  let params_ty, ret_ty = Frontend.split_function_type env ty in
  if params_ty = [] then failwith "embedded bindgen only supports function values";
  let params = List.map go params_ty in
  let ret = go ret_ty in
  params, ret

let emit_decl ~mod_prefix buf =
  let p fmt = Printf.bprintf buf fmt in
  let fields indent = List.iter (fun field ->
    p "%s%s %s;\n" indent (c_type_name ~mod_prefix field.rf_type) field.rf_name) in
  let struct_decl cname members =
    p "typedef struct {\n";
    fields "    " members;
    p "} %s;\n\n" cname
  in
  function
  | CT_opaque cname ->
      p "typedef struct %s_s *%s;\n" cname cname;
      p "void %s_destroy(%s *handle);\n\n" cname cname
  | CT_record r -> struct_decl r.ri_cname r.ri_fields
  | CT_option t as option ->
      let data = match t with CT_unit -> [] | _ -> [{ rf_name = "value"; rf_type = t }] in
      struct_decl (c_type_name ~mod_prefix option) ({ rf_name = "is_some"; rf_type = CT_bool } :: data)
  | CT_tuple ts as tuple -> struct_decl (c_type_name ~mod_prefix tuple) (Field.tuple ts)
  | CT_variant v ->
      let tag = if v.vi_const_only then "_" else "_TAG_" in
      p "typedef enum {\n";
      List.iteri (fun i ctor ->
        let value = if v.vi_const_only then ctor.vc_tag else i in
        p "    %s%s%s = %d,\n" (String.uppercase_ascii v.vi_cname) tag ctor.vc_name value)
        v.vi_ctors;
      if v.vi_const_only then p "} %s;\n\n" v.vi_cname else begin
        p "} %s_tag;\n" v.vi_cname;
        p "typedef struct {\n";
        p "    %s_tag tag;\n" v.vi_cname;
        p "    union {\n";
        List.iter (fun c ->
          if c.vc_args <> [] then begin
            p "        struct {\n";
            fields "            " (Field.tuple c.vc_args);
            p "        } %s;\n" c.vc_name
          end) v.vi_ctors;
        p "    } payload;\n";
        p "} %s;\n\n" v.vi_cname
      end
  | CT_unit | CT_int | CT_bool | CT_char | CT_bytes | CT_int_array -> ()

let fn_signature ~mod_prefix (call : Call.t) =
  let params = List.map (fun (name, ty) ->
      Printf.sprintf "%s %s" (c_type_name ~mod_prefix ty) name) call.arguments in
  let params = match call.result with
    | Update (handle, _) -> (handle ^ " *handle") :: params
    | Return _ -> params
  in
  let params = match Call.output call.result with
    | Some ty -> params @ [c_out_type_name ~mod_prefix ty ^ " *out"]
    | None -> params
  in
  let params = match params with [] -> "void" | _ -> String.concat ", " params in
  Printf.sprintf "ocamlcc_embedded_status %s(%s)" (Call.symbol ~mod_prefix call) params

let emit_validate_input buf expr ct =
  let p fmt = Printf.bprintf buf fmt in
  let rec go expr ty =
    let validate_fields expr = List.iter (fun field -> go (member expr field) field.rf_type) in
    match ty with
    | CT_unit | CT_bool | CT_char -> ()
    | CT_int ->
        p "    if (!ocamlcc_embedded_fits_int(%s)) return OCAMLCC_EMBEDDED_ERR_RANGE;\n" expr
    | (CT_bytes | CT_int_array) as array ->
        let limit = if array = CT_bytes then "BYTES" else "FIELDS" in
        p "    if (%s.len > 0 && %s.data == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n" expr expr;
        p "    if (%s.len > OCAMLCC_EMBEDDED_MAX_%s) return OCAMLCC_EMBEDDED_ERR_RANGE;\n" expr limit;
        if array = CT_int_array then begin
          p "    for (uint32_t _ai = 0; _ai < %s.len; ++_ai) {\n" expr;
          p "        if (!ocamlcc_embedded_fits_int(%s.data[_ai])) return OCAMLCC_EMBEDDED_ERR_RANGE;\n" expr;
          p "    }\n"
        end
    | CT_opaque _ ->
        p "    if (%s == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n" expr
    | CT_option t ->
        p "    if (%s.is_some) {\n" expr;
        (match t with CT_unit -> () | _ -> go (expr ^ ".value") t);
        p "    }\n"
    | CT_tuple ts -> validate_fields expr (Field.tuple ts)
    | CT_record r -> validate_fields expr r.ri_fields
    | CT_variant v ->
        if not v.vi_const_only then begin
          p "    switch (%s.tag) {\n" expr;
          List.iter (fun c ->
            p "    case %s_TAG_%s:\n" (String.uppercase_ascii v.vi_cname) c.vc_name;
            validate_fields (payload expr c) (Field.tuple c.vc_args);
            p "        break;\n") v.vi_ctors;
          p "    default: return OCAMLCC_EMBEDDED_ERR_RANGE;\n";
          p "    }\n"
        end
  in
  go expr ct

let emit_to_ocaml buf fresh expr ct =
  let p fmt = Printf.bprintf buf fmt in
  let rec go expr ty =
    let field_values expr = List.map (fun field -> go (member expr field) field.rf_type) in
    let emit_block hint expr fields =
      let vals = field_values expr fields in
      let v = fresh hint in
      p "    ocamlcc_embedded_value %s = ocamlcc_embedded_block(%d, (const ocamlcc_embedded_value[]){%s});\n"
        v (List.length vals) (String.concat ", " vals);
      v
    in
    match ty with
    | CT_unit -> "ocamlcc_embedded_int(0)"
    | CT_int | CT_char -> Printf.sprintf "ocamlcc_embedded_int((uint32_t)%s)" expr
    | CT_bool -> Printf.sprintf "ocamlcc_embedded_int(%s ? 1u : 0u)" expr
    | (CT_bytes | CT_int_array) as array ->
        let hint, routine = if array = CT_bytes then "bytes", "bytes" else "arr", "int_array" in
        let v = fresh hint in
        p "    ocamlcc_embedded_value %s = ocamlcc_embedded_%s_of_slice(%s.data, %s.len);\n"
          v routine expr expr;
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
    | CT_tuple ts -> emit_block "tup" expr (Field.tuple ts)
    | CT_record r -> emit_block "rec" expr r.ri_fields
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
                let vals = field_values (payload expr c) (Field.tuple args) in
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
  let rec go v dst ty =
    let decode_fields indent hint value dst =
      List.iteri (fun i field ->
        let v = fresh hint in
        p "%socamlcc_embedded_value %s = ocamlcc_embedded_field(%s, %d);\n" indent v value i;
        go v (member dst field) field.rf_type)
    in
    match ty with
    | CT_unit -> ()
    | CT_int -> p "    %s = ocamlcc_embedded_to_int(%s);\n" dst v
    | CT_bool -> p "    %s = ocamlcc_embedded_to_int(%s) != 0;\n" dst v
    | CT_char -> p "    %s = (uint8_t)ocamlcc_embedded_to_int(%s);\n" dst v
    | (CT_bytes | CT_int_array) as array ->
        let routine = if array = CT_bytes then "bytes" else "int_array" in
        let st = fresh "st" in
        p "    ocamlcc_embedded_status %s = ocamlcc_embedded_%s_copy_out(%s, &(%s));\n" st routine v dst;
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
    | CT_tuple ts -> decode_fields "    " "tupf" v dst (Field.tuple ts)
    | CT_record r -> decode_fields "    " "recf" v dst r.ri_fields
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
            decode_fields "            " "vf" v (payload dst c) (Field.tuple c.vc_args);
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
  Bindgen_interface.translate ?ast ~include_dirs ~nopervasives:true ~nostdlib:true
    ~filename source (fun tsig env ->
    let all_decls = ref [] in
    let seen_decl = Hashtbl.create 16 in
    let declare ct =
      let k = c_type_name ~mod_prefix ct in
      if not (Hashtbl.mem seen_decl k) then begin
        Hashtbl.add seen_decl k ();
        all_decls := ct :: !all_decls
      end;
      ct
    in
    let fns = ref [] in
    List.iter (fun (item : Typedtree.signature_item) ->
      match item.sig_desc with
      | Typedtree.Tsig_value vd ->
          let name = Ident.name vd.val_id in
          let slots = extract_slots_attr vd.val_attributes in
          let params, ret = convert_type ~mod_prefix ~declare env vd.val_val.val_type in
          fns := Call.create ~name ~slots params ret :: !fns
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
    List.iter (fun (call : Call.t) ->
      let counter = ref 0 in
      let fresh pfx = let n = !counter in incr counter; Printf.sprintf "_%s_%d" pfx n in
      cp "%s\n{\n" (fn_signature ~mod_prefix call);
      (match call.result with
      | Update _ ->
          cp "    if (handle == NULL || *handle == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n"
      | Return _ -> ());
      (match call.result, Call.output call.result with
      | Return (CT_opaque _), _ ->
          cp "    if (out == NULL || *out != NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n"
      | _, Some _ -> cp "    if (out == NULL) return OCAMLCC_EMBEDDED_ERR_NULL;\n"
      | _, None -> ());
      List.iter (fun (name, ty) -> emit_validate_input cbuf name ty) call.arguments;
      if call.slots > 0 then
        cp "    if (!ocamlcc_embedded_can_allocate(%du)) return OCAMLCC_EMBEDDED_ERR_CAPACITY;\n" call.slots;
      let args = List.map (fun (name, ty) -> emit_to_ocaml cbuf fresh name ty) call.arguments in
      let args = match call.result, args with
        | Update _, _ -> "(ocamlcc_embedded_value)*handle" :: args
        | Return _, [] -> ["ocamlcc_embedded_int(0)"]
        | Return _, _ -> args
      in
      cp "    ocamlcc_embedded_value _res = %s(%s);\n"
        (Embedded_c.exported_symbol modname call.name) (String.concat ", " args);
      (match call.result with
      | Update (handle, None) -> cp "    *handle = (%s)_res;\n" handle
      | Update (handle, Some payload) ->
          cp "    ocamlcc_embedded_value _next = ocamlcc_embedded_field(_res, 0);\n";
          cp "    ocamlcc_embedded_retain(_next);\n";
          let cleanup = Printf.sprintf "ocamlcc_embedded_release(_res); *handle = (%s)_next;" handle in
          let emit_field label index output ty =
            let field = fresh label in
            cp "    ocamlcc_embedded_value %s = ocamlcc_embedded_field(_res, %d);\n" field index;
            emit_from_ocaml ~mod_prefix ~cleanup cbuf fresh field output ty
          in
          (match payload with
          | CT_unit -> ()
          | CT_tuple types ->
              List.iteri (fun i -> emit_field "outf" (i + 1) (Printf.sprintf "out->f%d" i)) types
          | ty -> emit_field "outv" 1 "(*out)" ty);
          cp "    ocamlcc_embedded_release(_res);\n";
          cp "    *handle = (%s)_next;\n" handle
      | Return CT_unit -> cp "    (void)_res;\n"
      | Return (CT_opaque name) -> cp "    *out = (%s)_res;\n" name
      | Return ret ->
          emit_from_ocaml ~mod_prefix ~cleanup:"ocamlcc_embedded_release(_res);"
            cbuf fresh "_res" "(*out)" ret;
          cp "    ocamlcc_embedded_release(_res);\n");
      cp "    return OCAMLCC_EMBEDDED_OK;\n}\n\n") fns;

    let decl_syms = List.filter_map (function
      | CT_opaque cname -> Some (cname ^ "_destroy")
      | _ -> None) decls in
    let fn_syms = List.map (Call.symbol ~mod_prefix) fns in
    Ok {
      header = Buffer.contents hbuf;
      shim_c = Buffer.contents cbuf;
      exported_symbols = decl_syms @ fn_syms;
    })

let generate_file ?ast ?(include_dirs = []) ?header_include ?generated_header ~filename ~modname () =
  Bindgen_interface.from_file ~ast ~filename
    (generate ?ast ~include_dirs ?header_include ?generated_header ~filename ~modname)
