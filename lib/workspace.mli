include module type of struct include Pkg_build_types.Workspace end

val defaults : options
val merlin : Pkg_project.t -> (unit, string) result
val build : Pkg_project.t -> options -> (string, string) result
val publish : Pkg_project.t -> options -> into:string -> names:string list ->
  (string list, string) result
(** Build the locked dependency packages and copy their artifacts into
    [into/<name>/]: per-unit [.cmi]/[.o]/[.exports]/[.opt] files, the package
    archive with its [.a.opt] summary, the [units] list, and an [ldflags] file
    carrying the recipe link flags. With [names = []] every locked package is
    published; otherwise the named packages (which must be in the lock). *)
val run : Pkg_project.t -> options -> string list -> (unit, string) result
val test : Pkg_project.t -> options -> string list -> string list -> (unit, string) result

val inspect : Pkg_project.t -> ?verification:Proof_diagnostics.Mode.t -> ?source_root:string ->
  ?on_contracts:(Library_contracts.store -> unit) ->
  ?on_test:(name:string -> modname:string -> Typedtree.implementation -> unit) ->
  ?rewrite:(Parsetree.structure -> Parsetree.structure) ->
  ?interface:(modname:string -> Typedtree.signature -> unit) ->
  ?implementation:(modname:string -> Typedtree.implementation -> unit) ->
  unit -> (unit, string) result
(** Typecheck workspace units in dependency order with temporary interfaces. *)
