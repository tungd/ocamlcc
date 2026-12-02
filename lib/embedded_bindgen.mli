type generated = {
  header : string;
  shim_c : string;
  exported_symbols : string list;
}

val generate :
  ?ast:Parsetree.signature ->
  ?include_dirs:string list ->
  ?header_include:string ->
  ?generated_header:string ->
  filename:string ->
  modname:string ->
  string ->
  (generated, string) result
(** Walk a typed [.mli] signature via [Frontend.with_typed_interface] and emit a
    typed C11 header + shim wrapping the low-level [occ compile-embedded] ABI.
    Generated wrappers validate pointers, 31-bit integer ranges, and arena
    capacity, returning [ocamlcc_embedded_status] without exceptions or heap
    allocation. *)

val generate_file :
  ?ast:Parsetree.signature ->
  ?include_dirs:string list ->
  ?header_include:string ->
  ?generated_header:string ->
  filename:string ->
  modname:string ->
  unit ->
  (generated, string) result
(** Convenience wrapper reading [filename] from disk before calling [generate]. *)
