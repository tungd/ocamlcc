type fetch = url:string -> destination:string -> (unit, string) result

val path_for : string -> Ocpkg_format.recipe -> string
val contracts_dir : string -> string
val contract_pack_path : string -> Ocpkg_format.recipe -> string

val resolve :
  ?ppx:Ocpkg_format.Package_name.t list ->
  catalog:Ocpkg_format.recipe list ->
  Ocpkg_format.requirement list -> (Ocpkg_format.recipe list, string) result
(** Return dependencies before their users. *)

val pin :
  project_root:string -> catalog_root:string ->
  replacements:(Ocpkg_format.Package_name.t * string) list ->
  Ocpkg_format.recipe list -> (Ocpkg_format.recipe list, string) result
(** Verify curated local sources and pin explicit project replacements. *)

val archive :
  fetch:fetch -> offline:bool -> cache:string -> Ocpkg_format.archive ->
  (string, string) result

val verify : ?index:Digest_index.t -> vendor:string -> Ocpkg_format.recipe list -> (unit, string) result

val vendor :
  fetch:fetch -> offline:bool -> cache:string -> vendor:string ->
  project_root:string -> catalog_root:string ->
  Ocpkg_format.recipe list -> (unit, string) result

module Update : sig
  type t = Materialize of fetch | Refresh
end

val reconcile :
  mode:Update.t -> cache:(unit -> (string, string) result) -> directory:string -> project_root:string ->
  catalog_root:string -> previous:Ocpkg_format.recipe list ->
  next:Ocpkg_format.recipe list -> (unit -> (unit, string) result) ->
  (unit, string) result
(** Refresh replaces or removes existing trees offline and leaves missing
    packages for a later vendor command. Materialize also installs missing
    packages and may fetch archives. Both roll back tree moves if publication fails. *)
