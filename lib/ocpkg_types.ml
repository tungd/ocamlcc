let alphanumeric = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
  | _ -> false

let initial = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false
let identifier = function '_' -> true | c -> alphanumeric c

let is_module_name value =
  value <> "" && (match value.[0] with 'A' .. 'Z' -> true | _ -> false)
  && String.for_all identifier value

module Schema = struct
  module Package_name : sig
    type t
    val of_string : string -> (t, string) result
    val to_string : t -> string
    val compare : t -> t -> int
  end = struct
    type t = string
    let of_string text =
      let component value =
        value <> "" && String.for_all (function '_' | '-' -> true | c -> alphanumeric c) value
      in
      if List.for_all component (String.split_on_char '.' text)
      then Ok text else Error ("invalid package name: " ^ text)
    let to_string name = name
    let compare = String.compare
  end

  module Rel_path : sig
    type t
    val of_string : string -> (t, string) result
    val to_string : t -> string
    val resolve : root:string -> t -> string
  end = struct
    type t = string
    let of_string text =
      let unsafe = text = "" || text.[0] = '/'
        || (String.length text >= 2 && text.[1] = ':')
        || String.exists (function '\000' | '\r' | '\n' | '\\' -> true | _ -> false) text
      in
      let components = String.split_on_char '/' text in
      if unsafe || List.mem ".." components then Error ("invalid relative path: " ^ text)
      else match List.filter (fun part -> part <> "" && part <> ".") components with
        | [] -> Ok "."
        | parts -> Ok (String.concat "/" parts)
    let to_string path = path
    let resolve ~root path = Filename.concat root path
  end

  module Comp_input : sig
    type t
    val create : name:string -> source:string -> (t, string) result
    val name : t -> string
    val source : t -> Rel_path.t
  end = struct
    open Sys_util.Result_syntax

    type t = { name : string; source : Rel_path.t }

    let create ~name ~source =
      let* path = Rel_path.of_string name in
      let name = Rel_path.to_string path in
      let basename = Filename.basename name in
      let base = Filename.remove_extension basename in
      let valid =
        match Filename.extension basename with
        | ".ml" | ".mli" -> name = basename && String.for_all identifier base
        | ".c" | ".h" -> String.for_all (function '-' -> true | c -> identifier c) base
        | _ -> false
      in
      if base = "" || not (initial base.[0]) || not valid
      then Error ("invalid compilation input name: " ^ name)
      else
        let* source = Rel_path.of_string source in
        if Rel_path.to_string source = "." then Error "compilation input requires a source file"
        else Ok {name; source}
    let name input = input.name
    let source input = input.source
  end

  type requirement = { name : Package_name.t; version : string }
  type kind = Exe | Shared | Static | Ppx
  module Rewriter = struct
    type t = { package : Package_name.t; args : string list }
  end
  module C_port = struct
    module Requirement : sig
      type t
      val of_fields : string list -> (t, string) result
      val fields : t -> string list
    end = struct
      type t = { name : string; version : (string * string) option }

      let of_fields fields =
        let valid_name name =
          name <> "" && alphanumeric name.[0]
          && String.for_all (function '+' | '-' | '_' | '.' -> true | c -> alphanumeric c) name
        in
        match fields with
        | [name] when valid_name name -> Ok {name; version = None}
        | [name; op; version] when valid_name name && List.mem op ["="; "<"; ">"; "<="; ">="]
            && version <> "" && String.for_all (fun c -> Char.code c > 32 && c <> '\127') version ->
            Ok {name; version = Some (op, version)}
        | _ -> Error "expected pkg_config NAME [OP VERSION]"

      let fields {name; version} =
        name :: Option.fold ~none:[] ~some:(fun (op, version) -> [op; version]) version
    end

    type t = {
      include_dirs : Rel_path.t list;
      pkg_config : Requirement.t list;
      cflags : string list;
      ldflags : string list;
    }

    let empty = {include_dirs = []; pkg_config = []; cflags = []; ldflags = []}
  end
  type test = { name : Package_name.t; entry : string; source_dir : string option }
  type archive = { url : string; digest : Sha256.t; root : Rel_path.t }
  type source = Archive of archive | Local of Rel_path.t | Replacement of string
  type wrapping = Flat | Wrapped of string
  type manifest = {
    project : Package_name.t;
    kind : kind;
    entry : string option;
    source_dirs : Rel_path.t list;
    snapshot : string;
    requirements : requirement list;
    ppx : Rewriter.t list;
    c_sources : Rel_path.t list;
    c_port : C_port.t;
    public_mli : Rel_path.t list;
    replacements : (Package_name.t * string) list;
    paths : (Package_name.t * string) list;
    overlays : string list;
    source_files : string list;
    excludes : Rel_path.t list;
    link_objects : string list;
    wrapping : wrapping;
    exports : string list;
    tests : test list;
  }

  type path_lock = {
    path_name : Package_name.t;
    directory : string;
  }

  type contract_pack = {
    schema : int;
    revision : string;
    path : Rel_path.t;
    digest : Sha256.t;
  }

  type contract_index_entry = {
    package : requirement;
    source_digest : Sha256.t;
    pack : contract_pack;
  }

  type recipe = {
    package : requirement;
    dependencies : Package_name.t list;
    source : source;
    tree : Sha256.t;
    wrapping : wrapping;
    files : Comp_input.t list;
    exports : string list;
    executable : Package_name.t option;
    is_ppx : bool;
    preprocess : Rewriter.t list;
    c_port : C_port.t;
    license : string option;
    contract_pack : contract_pack option;
  }
  type lock = {
    catalog : string;
    digest : Sha256.t;
    packages : recipe list;
    path_packages : path_lock list;
  }
end
