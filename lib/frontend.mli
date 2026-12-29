type error = { msg : string }

val error_msg : exn -> string
val parse_file : (Lexing.lexbuf -> 'a) -> filename:string -> string -> 'a

val with_interface_env :
  ?include_dirs:string list ->
  ?hidden_include_dirs:string list ->
  ?nostdlib:bool ->
  ?no_alias_deps:bool ->
  ?open_modules:string list ->
  filename:string ->
  string ->
  (Env.t -> Parsetree.signature -> 'a) ->
  ('a, error) result
(** Parse an interface source string and provide a temporary compiler typing environment. *)

val split_function_type : Env.t -> Types.type_expr -> Types.type_expr list * Types.type_expr

val matches_cmi : symbol:string -> string -> bool
(** Match a qualified value to the actual interface selected for the current
    unit. Identical signatures from unrelated packages are not interchangeable. *)

val iter_signature_slots : (Types.signature_item -> int option -> unit) -> Types.signature -> unit
(** Traverse in declaration order and identify each item's runtime slot. *)

module Implementation : sig
  type t = {
    lambda : Lambda.program;
    cmis : (string * string) list;
    interface : string option;
    nonsuspending_externals : string list;
  }
end

val with_implementation :
  ?ast:Parsetree.structure ->
  ?include_dirs:string list ->
  ?hidden_include_dirs:string list ->
  ?output_prefix:string ->
  ?interface_cmi:string ->
  ?emit_cmi:bool ->
  ?nopervasives:bool ->
  ?nostdlib:bool ->
  ?no_alias_deps:bool ->
  ?nolabels:bool ->
  ?open_modules:string list ->
  ?source_file:string ->
  filename:string ->
  modname:string ->
  string ->
  (Unit_info.t -> Typedtree.implementation -> 'a) ->
  ('a, error) result
(** Visit the typed unit before Lambda lowering, with its environment active.
    [interface_cmi] selects the interface from the build graph, even when its
    source is in another directory or uses different filename casing. *)

val compile_unit :
  ?ast:Parsetree.structure ->
  ?include_dirs:string list ->
  ?hidden_include_dirs:string list ->
  ?output_prefix:string ->
  ?interface_cmi:string ->
  ?emit_cmi:bool ->
  ?nopervasives:bool ->
  ?nostdlib:bool ->
  ?no_alias_deps:bool ->
  ?nolabels:bool ->
  ?open_modules:string list ->
  resolve_imports:bool ->
  ?source_file:string ->
  filename:string ->
  modname:string ->
  string ->
  (Implementation.t, error) result
(** Return Lambda and its interface. [resolve_imports] also records the
    interfaces loaded by the typechecker. [source_file] can select the disk
    path for the companion interface while [filename] holds source locations. *)

val compile_implementation :
  ?ast:Parsetree.structure ->
  ?include_dirs:string list ->
  ?hidden_include_dirs:string list ->
  ?output_prefix:string ->
  ?emit_cmi:bool ->
  ?nopervasives:bool ->
  ?nostdlib:bool ->
  ?no_alias_deps:bool ->
  ?nolabels:bool ->
  ?open_modules:string list ->
  filename:string ->
  modname:string ->
  string ->
  (Lambda.program, error) result
(** Parse, typecheck, and translmod the given OCaml source. [modname] must be
    the capitalised module name implied by [filename]. *)

val compile_interface :
  ?visit:(Typedtree.signature -> unit) ->
  ?ast:Parsetree.signature ->
  ?include_dirs:string list ->
  ?hidden_include_dirs:string list ->
  ?output_prefix:string ->
  ?nopervasives:bool ->
  ?nostdlib:bool ->
  ?no_alias_deps:bool ->
  ?nolabels:bool ->
  ?open_modules:string list ->
  filename:string ->
  modname:string ->
  string ->
  (string, error) result
(** Parse, typecheck, and write [.cmi] for an OCaml [.mli] interface file.
    Returns the path to the written [.cmi] file. *)

val with_typed_interface :
  ?ast:Parsetree.signature ->
  ?include_dirs:string list ->
  ?nopervasives:bool ->
  ?nostdlib:bool ->
  filename:string ->
  string ->
  (Typedtree.signature -> Env.t -> 'a) ->
  ('a, error) result
(** Parse and typecheck an [.mli] interface via [Typemod.type_interface] and
    run a callback over the typed signature and environment while compiler-libs
    flags are active. *)
