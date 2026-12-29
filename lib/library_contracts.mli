(** Loading, signature validation, and body verification for dependency contracts. *)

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

type store

val empty : store
val merge : store -> store -> store
val entries : store -> entry list
val find : store -> string -> entry option
val capability_imports : store -> (string * string * Capability_analysis.summary) list
val origin_string : origin -> string
val evidence_string : evidence -> string
val entry_json : entry -> string

val load_inline_only :
  package:string ->
  wrapping:Ocpkg_format.wrapping ->
  exports:string list ->
  cmi_dir:string ->
  mli_files:string list ->
  (store, string) result

val validate_sidecar :
  stdlib_dir:string ->
  include_dirs:string list ->
  hidden_include_dirs:string list ->
  wrapping:Ocpkg_format.wrapping ->
  exports:string list ->
  package:string ->
  version:string ->
  pack_digest:string ->
  pack_dir:string ->
  cmi_dir:string ->
  (store, string) result

val load_package :
  tools:Pkg_toolchain.t ->
  scope:Pkg_compile.scope ->
  wrapping:Ocpkg_format.wrapping ->
  exports:string list ->
  ?rewriter:Pkg_compile.Rewriter.t ->
  ?imports:store ->
  package:string ->
  version:string ->
  ?pack_digest:string ->
  ?pack_dir:string ->
  cmi_dir:string ->
  sources:string list ->
  unit ->
  (store, string) result

val import : store -> Proof_check.t -> unit
(** Supply the same capability evidence, resource signatures and value bodies to explicit
    proofs and automatic compiler diagnostics. *)
