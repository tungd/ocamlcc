open Sys_util.Result_syntax

type spec = { prog : string; args : string list }

let parse_command text =
  let length = String.length text in
  let blank = function ' ' | '\t' | '\r' | '\n' -> true | _ -> false in
  let word = Buffer.create 32 in
  let rec words acc i =
    if i = length then
      match List.rev acc with
      | prog :: args when prog <> "" -> Ok { prog; args }
      | _ -> Error "empty PPX command"
    else if blank text.[i] then words acc (i + 1)
    else token acc None i
  and token acc quote i =
    match quote with
    | Some _ when i = length -> Error "unterminated quote in PPX command"
    | _ when i = length || (quote = None && blank text.[i]) ->
        let arg = Buffer.contents word in
        Buffer.clear word;
        words (arg :: acc) i
    | Some c when text.[i] = c -> token acc None (i + 1)
    | None when text.[i] = '\'' || text.[i] = '"' ->
        token acc (Some text.[i]) (i + 1)
    | _ when text.[i] = '\\' && quote <> Some '\'' ->
        if i + 1 = length then Error "unfinished escape in PPX command"
        else begin
          Buffer.add_char word text.[i + 1];
          token acc quote (i + 2)
        end
    | _ ->
        Buffer.add_char word text.[i];
        token acc quote (i + 1)
  in
  if String.contains text '\000' then Error "NUL in PPX command" else words [] 0

module Syntax = struct
  type ast = Implementation of Parsetree.structure | Interface of Parsetree.signature

  type 'a t = {
    magic : string;
    parse : Lexing.lexbuf -> 'a;
    print : Format.formatter -> 'a -> unit;
    add_context : 'a -> 'a;
    drop_context : 'a -> 'a;
    pack : 'a -> ast;
  }

  let implementation = {
    magic = Config.ast_impl_magic_number; parse = Parse.implementation; print = Pprintast.structure;
    add_context = Ast_mapper.add_ppx_context_str ~tool_name:"occ";
    drop_context = Ast_mapper.drop_ppx_context_str ~restore:false;
    pack = (fun tree -> Implementation tree);
  }

  let interface = {
    magic = Config.ast_intf_magic_number; parse = Parse.interface; print = Pprintast.signature;
    add_context = Ast_mapper.add_ppx_context_sig ~tool_name:"occ";
    drop_context = Ast_mapper.drop_ppx_context_sig ~restore:false;
    pack = (fun tree -> Interface tree);
  }
end

(* This is Pparse's wire format with the filename scoped to the request.
   Pparse.read_ast and write_ast use the compiler's global input name. *)
let write_ast (syntax : 'a Syntax.t) ~filename path (ast : 'a) =
  Out_channel.with_open_bin path (fun output ->
    output_string output syntax.magic;
    Marshal.to_channel output filename [];
    Marshal.to_channel output ast [])

let read_ast (syntax : 'a Syntax.t) path : 'a =
  In_channel.with_open_bin path (fun input ->
    let expected = syntax.magic in
    if really_input_string input (String.length expected) <> expected then
      failwith "wrong OCaml AST kind or version";
    let (_ : string) = Marshal.from_channel input in
    Marshal.from_channel input)

let protect filename label f =
  try f () with
  | Sys_error msg | Failure msg -> Error (filename ^ ": " ^ label ^ ": " ^ msg)
  | End_of_file -> Error (filename ^ ": " ^ label ^ ": truncated OCaml AST")
  | Unix.Unix_error (code, op, path) ->
      Error (filename ^ ": " ^ label ^ ": " ^ Sys_util.unix_error code op path)

let rewrite syntax ~specs ~filename ast =
  match specs with
  | [] -> Ok ast
  | _ ->
      protect filename "PPX" (fun () ->
        Sys_util.with_temp_dir "occ-ppx-" (fun dir ->
          let initial = Filename.concat dir "input.ast" in
          write_ast syntax ~filename initial (syntax.add_context ast);
          let rec run input index = function
            | [] -> assert false
            | { prog; args } :: rest ->
                let command = String.concat " " (List.map Filename.quote (prog :: args)) in
                let label = "PPX " ^ command in
                let output = Filename.concat dir (string_of_int index ^ ".ast") in
                let* () =
                  Sys_util.run_cmd ~verbose:false prog (args @ [input; output])
                  |> Result.map_error (fun msg -> filename ^ ": " ^ label ^ ": " ^ msg)
                in
                match rest with
                | [] -> protect filename label (fun () -> Ok (syntax.drop_context (read_ast syntax output)))
                | _ -> run output (index + 1) rest
          in
          run initial 0 specs))

let parse_and_rewrite (syntax : 'a Syntax.t) ~specs ~filename ~path =
  match Frontend.parse_file syntax.parse ~filename path with
  | ast -> rewrite syntax ~specs ~filename ast
  | exception exn ->
      let msg = match Location.error_of_exn exn with
        | Some (`Ok report) -> Format.asprintf "%a" Location.print_report report
        | _ -> Printf.sprintf "%s: %s" filename (Printexc.to_string exn)
      in
      Error msg

let dump (syntax : 'a Syntax.t) dump_source ast =
  if dump_source then Format.eprintf "%a@." syntax.print ast

let prepare syntax ~specs ~dump_source filename =
  if specs = [] && not dump_source then Ok None
  else
    let+ ast = parse_and_rewrite syntax ~specs ~filename ~path:filename in
    dump syntax dump_source ast;
    Some ast

let prepare_implementation = prepare Syntax.implementation
let prepare_interface = prepare Syntax.interface

module Prepared = struct
  module Files = Map.Make (String)

  type entry = { artifact : string; magic : string; fingerprint : string Lazy.t }
  type t = entry Files.t

  let empty = Files.empty

  type cache = { store : string; hasher : Build_cache.hasher; recipe : (string * string) list }
  type storage = Temporary of string | Cached of cache

  let store_ast storage (syntax : 'a Syntax.t) ~specs ~filename ~path =
      let rewrite () = parse_and_rewrite syntax ~specs ~filename ~path in
      match storage with
      | Temporary directory ->
          let* ast = rewrite () in
          protect filename "PPX staging" (fun () ->
            let artifact = Filename.temp_file ~temp_dir:directory "rewritten-" ".ast" in
            write_ast syntax ~filename artifact ast;
            Ok (artifact, ast))
      | Cached { store; hasher; recipe } ->
          let* digest = Sha256.file path in
          let key = Build_cache.key
            (["ppx_ast", "1"; "kind", syntax.magic; "source_path", filename;
              "source", Sha256.to_hex digest] @ recipe) in
          let* artifact = Build_cache.ensure_file ~hasher ~store ~key "rewritten.ast" (fun artifact ->
            let+ ast = rewrite () in
            write_ast syntax ~filename artifact ast) in
          protect filename "PPX cache" (fun () -> Ok (artifact, read_ast syntax artifact))

  let load_files ?(source_path = Fun.id) storage ~specs ~dump_source files =
    Sys_util.Result_list.fold_left (fun trees filename ->
      if Files.mem filename trees then Ok trees
      else
        let load (type a) (syntax : a Syntax.t) =
          let+ artifact, ast = store_ast storage syntax ~specs ~filename:(source_path filename) ~path:filename in
          dump syntax dump_source ast;
          let fingerprint = lazy (
            let ast = read_ast syntax artifact in
            Sha256.(to_hex (string (Marshal.to_string (syntax.pack ast) [])))) in
          Files.add filename { artifact; magic = syntax.magic; fingerprint } trees
        in
        if Filename.check_suffix filename ".mli" then load Syntax.interface
        else load Syntax.implementation) empty files

  let with_load ?source_path ~specs ~dump_source files use =
    if specs = [] && not dump_source then use empty
    else
      Sys_util.io_result (fun () ->
        Sys_util.with_temp_dir "occ-prepared-" (fun directory ->
          let* trees = load_files ?source_path (Temporary directory) ~specs ~dump_source files in
          use trees))

  let load_cached ?source_path ~store ~hasher ~driver_digest spec files =
    let recipe = ["driver", Sha256.to_hex driver_digest; "cwd", Sys.getcwd ()]
      @ List.map (fun arg -> "arg", arg) spec.args in
    load_files ?source_path (Cached { store; hasher; recipe }) ~specs:[spec] ~dump_source:false files

  let find (syntax : 'a Syntax.t) trees filename =
    match Files.find_opt filename trees with
    | Some { artifact; magic; _ } when magic = syntax.magic ->
        protect filename "prepared PPX" (fun () -> Ok (Some (read_ast syntax artifact)))
    | _ -> Ok None

  let implementation = find Syntax.implementation
  let interface = find Syntax.interface

  let cache_fields trees filename =
    match Files.find_opt filename trees with
    | None -> []
    | Some { fingerprint; _ } -> ["rewritten_ast", Lazy.force fingerprint]
end
