(** Read-only disk-usage reporting for workspace and shared cache artifacts. *)

type scope = Workspace | Shared_cache

type category_metrics = {
  id : string;
  label : string;
  scope : scope;
  files : int;
  unique_inodes : int;
  logical_bytes : int64;
  allocated_bytes : int64;
  duplicate_content_bytes : int64;
}

type totals = {
  files : int;
  unique_inodes : int;
  logical_bytes : int64;
  allocated_bytes : int64;
  duplicate_content_bytes : int64;
}

type report = {
  workspace : string option;
  shared_cache : string;
  categories : category_metrics list;
  workspace_totals : totals;
  shared_cache_totals : totals;
  overall : totals;
  shared_extents : string;
}

val analyze : ?workspace:string -> shared_cache:string -> unit -> (report, string) result
(** Scan the optional workspace and shared cache without modifying them. *)

val format_text : report -> string
val format_json : report -> string

val run : ?workspace:Pkg_project.t -> json:bool -> unit -> (string, string) result
(** Collect and render disk usage for the current workspace (if any) and shared cache. *)
