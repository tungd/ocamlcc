(** Policy-driven, lease-aware cache pruning for shared and workspace caches. *)

type options = {
  dry_run : bool;
  max_age_days : float option;
  max_size_mb : int64 option;
  include_workspace : bool;
  json : bool;
}

type report = {
  dry_run : bool;
  shared_cache : string;
  workspace : string option;
  estimated_reclaimable_bytes : int64;
  actual_reclaimed_bytes : int64;
  removed_entries : int;
  skipped_leased : int;
  corrupt_or_temp_removed : int;
  remaining_bytes : int64;
}

val prune :
  ?now:float -> ?workspace:string -> shared_cache:string -> options ->
  (report, string) result
(** Safely prune obsolete cache entries while respecting live reader leases and
    never touching sources, vendor trees, archives, stat-index, or bin outputs. *)

val format_text : report -> string
val format_json : report -> string

val run : ?workspace:Pkg_project.t -> string list -> (string, string) result
(** Parse CLI flags and execute [prune]. *)
