open Types

(* ARC stubs over the vendored libyaml: the parser and emitter structs are
   opaque in C wrappers (see yaml_stubs.c); events live inside the wrapper
   and are read through the accessor stubs. *)
module B = struct
  type handle

  external parser_make : unit -> handle = "oyaml_parser_make"
  external parser_init : handle -> int = "oyaml_parser_init"
  external parser_set_input : handle -> string -> unit = "oyaml_parser_set_input"
  external parser_parse : handle -> int = "oyaml_parser_parse"
  external parser_free : handle -> unit = "oyaml_parser_free"
  external parser_problem : handle -> string option = "oyaml_parser_problem"
  external parser_problem_value : handle -> int = "oyaml_parser_problem_value"
  external parser_problem_offset : handle -> int = "oyaml_parser_problem_offset"

  external event_type : handle -> int = "oyaml_event_type"
  external event_marks : handle -> int array = "oyaml_event_marks"
  external event_encoding : handle -> int = "oyaml_event_encoding"
  external event_version : handle -> (int * int) option = "oyaml_event_version"
  external event_scalar_anchor : handle -> string option = "oyaml_event_scalar_anchor"
  external event_scalar_tag : handle -> string option = "oyaml_event_scalar_tag"
  external event_scalar_value : handle -> string = "oyaml_event_scalar_value"
  external event_scalar_plain_implicit : handle -> int = "oyaml_event_scalar_plain_implicit"
  external event_scalar_quoted_implicit : handle -> int = "oyaml_event_scalar_quoted_implicit"
  external event_scalar_style : handle -> int = "oyaml_event_scalar_style"
  external event_mapping_anchor : handle -> string option = "oyaml_event_mapping_anchor"
  external event_mapping_tag : handle -> string option = "oyaml_event_mapping_tag"
  external event_mapping_implicit : handle -> int = "oyaml_event_mapping_implicit"
  external event_mapping_style : handle -> int = "oyaml_event_mapping_style"
  external event_sequence_anchor : handle -> string option = "oyaml_event_sequence_anchor"
  external event_sequence_tag : handle -> string option = "oyaml_event_sequence_tag"
  external event_sequence_implicit : handle -> int = "oyaml_event_sequence_implicit"
  external event_sequence_style : handle -> int = "oyaml_event_sequence_style"
  external event_document_implicit : handle -> int = "oyaml_event_document_implicit"
  external event_alias_anchor : handle -> string option = "oyaml_event_alias_anchor"

  external emitter_make : unit -> handle = "oyaml_emitter_make"
  external emitter_free : handle -> unit = "oyaml_emitter_free"
  external emitter_emit : handle -> int = "oyaml_emitter_emit"
  external emitter_flush : handle -> int = "oyaml_emitter_flush"
  external emitter_written : handle -> int = "oyaml_emitter_written"
  external emitter_output : handle -> string = "oyaml_emitter_output"

  external event_stream_start_init : handle -> int -> int = "oyaml_event_stream_start_init"
  external event_stream_end_init : handle -> int = "oyaml_event_stream_end_init"
  external event_document_start_init : handle -> (int * int) option -> int -> int
    = "oyaml_event_document_start_init"
  external event_document_end_init : handle -> int -> int = "oyaml_event_document_end_init"
  external event_scalar_init : handle -> string option -> string option -> string -> int -> int -> int -> int
    = "oyaml_event_scalar_init"
  external event_sequence_start_init : handle -> string option -> string option -> int -> int -> int
    = "oyaml_event_sequence_start_init"
  external event_sequence_end_init : handle -> int = "oyaml_event_sequence_end_init"
  external event_mapping_start_init : handle -> string option -> string option -> int -> int -> int
    = "oyaml_event_mapping_start_init"
  external event_mapping_end_init : handle -> int = "oyaml_event_mapping_end_init"
  external event_alias_init : handle -> string option -> int = "oyaml_event_alias_init"
end

(* libyaml enum values *)
let encoding_to_int = function
  | `Any -> 0
  | `Utf8 -> 1
  | `Utf16le -> 2
  | `Utf16be -> 3

let scalar_style_to_int = function
  | `Any -> 0
  | `Plain -> 1
  | `Single_quoted -> 2
  | `Double_quoted -> 3
  | `Literal -> 4
  | `Folded -> 5

let layout_style_to_int = function
  | `Any -> 0
  | `Block -> 1
  | `Flow -> 2

let encoding_of_int = function
  | 0 -> `Any
  | 1 -> `Utf8
  | 2 -> `Utf16le
  | 3 -> `Utf16be
  | e -> raise (Invalid_argument ("invalid encoding " ^ string_of_int e))

let scalar_style_of_int = function
  | 0 -> `Any
  | 1 -> `Plain
  | 2 -> `Single_quoted
  | 3 -> `Double_quoted
  | 4 -> `Literal
  | 5 -> `Folded
  | e -> raise (Invalid_argument ("invalid scalar style" ^ string_of_int e))

let layout_style_of_int = function
  | 0 -> `Any
  | 1 -> `Block
  | 2 -> `Flow
  | e -> raise (Invalid_argument ("invalid layout style" ^ string_of_int e))

let error_to_msg e =
  match e with
  | `None -> "No error"
  | `Memory -> "Reader error"
  | `Scanner -> "Scanner error"
  | `Parser -> "Parser error"
  | `Composer -> "Composer error"
  | `Writer -> "Writer error"
  | `Emitter -> "Emitter error"

let version_of_directive ~major ~minor =
  match (major, minor) with
  | 1, 1 -> `V1_1
  | 1, 2 -> `V1_2
  | _ ->
      raise
        (Invalid_argument
           (Printf.sprintf "Unsupported Yaml version %d.%d" major minor))

let directive_of_version = function `V1_1 -> (1, 1) | `V1_2 -> (1, 2)

type tag_directive = { handle : string; prefix : string }

module Mark = struct
  type t = { index : int; line : int; column : int }

  (* the stub returns [start_index; start_line; start_column;
     end_index; end_line; end_column] *)
  let of_marks marks offset =
    let get i = marks.(offset + i) in
    { index = get 0; line = get 1; column = get 2 }
end

module Event = struct
  type pos = { start_mark : Mark.t; end_mark : Mark.t }

  type t =
    | Stream_start of { encoding : encoding }
    | Document_start of { version : version option; implicit : bool }
    | Document_end of { implicit : bool }
    | Mapping_start of {
        anchor : string option;
        tag : string option;
        implicit : bool;
        style : layout_style;
      }
    | Mapping_end
    | Stream_end
    | Scalar of Types.scalar
    | Sequence_start of {
        anchor : string option;
        tag : string option;
        implicit : bool;
        style : layout_style;
      }
    | Sequence_end
    | Alias of { anchor : string }
    | Nothing

  let of_ffi p =
    let marks = B.event_marks p in
    let start_mark = Mark.of_marks marks 0 in
    let end_mark = Mark.of_marks marks 3 in
    let pos = { start_mark; end_mark } in
    let r =
      (* event types: no=0, stream_start=1, stream_end=2, document_start=3,
         document_end=4, alias=5, scalar=6, sequence_start=7,
         sequence_end=8, mapping_start=9, mapping_end=10 *)
      match B.event_type p with
      | 1 ->
          let encoding = encoding_of_int (B.event_encoding p) in
          Stream_start { encoding }
      | 3 ->
          let version =
            match B.event_version p with
            | None -> None
            | Some (major, minor) -> Some (version_of_directive ~major ~minor)
          in
          let implicit = B.event_document_implicit p <> 0 in
          Document_start { version; implicit }
      | 4 -> Document_end { implicit = B.event_document_implicit p <> 0 }
      | 9 ->
          Mapping_start
            { anchor = B.event_mapping_anchor p;
              tag = B.event_mapping_tag p;
              implicit = B.event_mapping_implicit p <> 0;
              style = layout_style_of_int (B.event_mapping_style p) }
      | 6 ->
          Scalar
            { anchor = B.event_scalar_anchor p;
              tag = B.event_scalar_tag p;
              value = B.event_scalar_value p;
              plain_implicit = B.event_scalar_plain_implicit p <> 0;
              quoted_implicit = B.event_scalar_quoted_implicit p <> 0;
              style = scalar_style_of_int (B.event_scalar_style p) }
      | 7 ->
          Sequence_start
            { anchor = B.event_sequence_anchor p;
              tag = B.event_sequence_tag p;
              implicit = B.event_sequence_implicit p <> 0;
              style = layout_style_of_int (B.event_sequence_style p) }
      | 8 -> Sequence_end
      | 10 -> Mapping_end
      | 2 -> Stream_end
      | 5 ->
          let anchor =
            match B.event_alias_anchor p with
            | None -> raise (Invalid_argument "empty anchor alias")
            | Some a -> a
          in
          Alias { anchor }
      | 0 -> Nothing
      | i ->
          raise
            (Invalid_argument
               ("Unexpected event, internal library error " ^ string_of_int i))
    in
    (r, pos)
end

let version = "0.2.5"

let get_version () = (0, 2, 5)

type parser = { p : B.handle }

let parser str =
  let p = B.parser_make () in
  let r = B.parser_init p in
  B.parser_set_input p str;
  match r with
  | 1 -> Ok { p }
  | n -> Error (`Msg ("error initialising parser: " ^ string_of_int n))

let do_parse { p; _ } =
  let r = B.parser_parse p in
  let describe_problem () =
    match B.parser_problem p with
    | None -> "(no problem description)"
    | Some s ->
        s
        ^ " character "
        ^ string_of_int (B.parser_problem_value p)
        ^ " position "
        ^ string_of_int (B.parser_problem_offset p)
  in
  match r with
  | 1 -> Event.of_ffi p |> Result.ok
  | n ->
      Error
        (`Msg
          ("error calling parser: "
          ^ describe_problem ()
          ^ " returned: "
          ^ string_of_int n))

type emitter = { e : B.handle }

let emitter ?(len = 65535 * 4) () =
  let _cap = len in
  let e = B.emitter_make () in
  Ok { e }

let emitter_written (_ : emitter) = 0

let emitter_buf { e; _ } = B.emitter_output e

let check l a =
  match a with
  | 0 -> Error (`Msg (l ^ " failed"))
  | 1 -> Ok ()

let check_emit l { e; _ } a =
  Result.bind (check l a) @@ fun () -> check l @@ B.emitter_emit e

let stream_start t encoding =
  check_emit "stream_start" t
  @@ B.event_stream_start_init t.e (encoding_to_int encoding)

let stream_end t = check_emit "stream_end" t @@ B.event_stream_end_init t.e

let document_start ?version ?(implicit = true) t =
  let ver =
    match version with
    | None -> None
    | Some v ->
        let major, minor = directive_of_version v in
        Some (major, minor)
  in
  check_emit "doc_start" t
  @@ B.event_document_start_init t.e ver (if implicit then 1 else 0)

let document_end ?(implicit = true) t =
  check_emit "doc_end" t @@ B.event_document_end_init t.e (if implicit then 1 else 0)

let scalar ({ plain_implicit; quoted_implicit; anchor; tag; style; value } : Types.scalar) t =
  check_emit "scalar" t
  @@ B.event_scalar_init t.e anchor tag value
       (if plain_implicit then 1 else 0)
       (if quoted_implicit then 1 else 0)
       (scalar_style_to_int style)

let sequence_start ?anchor ?tag ?(implicit = true) ?(style = `Block) (t : emitter) =
  check_emit "seq_start" t
  @@ B.event_sequence_start_init t.e anchor tag
       (if implicit then 1 else 0)
       (layout_style_to_int style)

let sequence_end t = check_emit "seq_end" t @@ B.event_sequence_end_init t.e

let mapping_start ?anchor ?tag ?(implicit = true) ?(style = `Block) (t : emitter) =
  check_emit "mapping_start" t
  @@ B.event_mapping_start_init t.e anchor tag
       (if implicit then 1 else 0)
       (layout_style_to_int style)

let mapping_end t =
  check_emit "mapping_end" t @@ B.event_mapping_end_init t.e

let alias t value = check_emit "alias" t @@ B.event_alias_init t.e (Some value)

let emit t =
  let open Event in
  function
  | Stream_start { encoding } -> stream_start t encoding
  | Document_start { version; implicit } -> document_start ?version ~implicit t
  | Document_end { implicit } -> document_end ~implicit t
  | Mapping_start { anchor; tag; implicit; style } ->
      mapping_start ?anchor ?tag ~implicit ~style t
  | Mapping_end -> mapping_end t
  | Stream_end -> stream_end t
  | Scalar s -> scalar s t
  | Sequence_start { anchor; tag; implicit; style } ->
      sequence_start ?anchor ?tag ~implicit ~style t
  | Sequence_end -> sequence_end t
  | Alias { anchor } -> alias t anchor
  | Nothing -> Ok ()
