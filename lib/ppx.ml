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

type _ syntax =
  | Impl : Parsetree.structure syntax
  | Intf : Parsetree.signature syntax

let magic : type a. a syntax -> string = function
  | Impl -> Config.ast_impl_magic_number
  | Intf -> Config.ast_intf_magic_number

let add_context : type a. a syntax -> a -> a = function
  | Impl -> Ast_mapper.add_ppx_context_str ~tool_name:"occ"
  | Intf -> Ast_mapper.add_ppx_context_sig ~tool_name:"occ"

let drop_context : type a. a syntax -> a -> a = function
  | Impl -> Ast_mapper.drop_ppx_context_str ~restore:false
  | Intf -> Ast_mapper.drop_ppx_context_sig ~restore:false

(* This is Pparse's wire format with the filename scoped to the request.
   Pparse.read_ast and write_ast use the compiler's global input name. *)
let write_ast syntax ~filename path ast =
  Out_channel.with_open_bin path (fun output ->
    output_string output (magic syntax);
    Marshal.to_channel output filename [];
    Marshal.to_channel output ast [])

let read_ast : type a. a syntax -> string -> a = fun syntax path ->
  In_channel.with_open_bin path (fun input ->
    let expected = magic syntax in
    if really_input_string input (String.length expected) <> expected then
      failwith "wrong OCaml AST kind or version";
    let (_ : string) = Marshal.from_channel input in
    Marshal.from_channel input)

let rewrite syntax ~specs ~filename ast =
  match specs with
  | [] -> Ok ast
  | _ ->
      let protect label f =
        try f () with
        | Sys_error msg | Failure msg -> Error (filename ^ ": " ^ label ^ ": " ^ msg)
        | End_of_file -> Error (filename ^ ": " ^ label ^ ": truncated OCaml AST")
        | Unix.Unix_error (code, op, path) ->
            Error (Printf.sprintf "%s: %s: %s %s: %s"
                     filename label op path (Unix.error_message code))
      in
      protect "PPX" (fun () ->
        let dir = Filename.temp_dir "occ-ppx-" "" in
        Fun.protect ~finally:(fun () -> Sys_util.rm_rf dir) (fun () ->
          let initial = Filename.concat dir "input.ast" in
          write_ast syntax ~filename initial (add_context syntax ast);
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
                | [] -> protect label (fun () -> Ok (drop_context syntax (read_ast syntax output)))
                | _ -> run output (index + 1) rest
          in
          run initial 0 specs))

let rewrite_implementation = rewrite Impl
let rewrite_interface = rewrite Intf

let parse_and_rewrite parse rewrite ~specs ~filename ~path =
  match
    let source = Sys_util.read_file path in
    let lexbuf = Lexing.from_string source in
    Lexing.set_filename lexbuf filename;
    parse lexbuf
  with
  | ast -> rewrite ~specs ~filename ast
  | exception exn ->
      let msg = match Location.error_of_exn exn with
        | Some (`Ok report) -> Format.asprintf "%a" Location.print_report report
        | _ -> Printf.sprintf "%s: %s" filename (Printexc.to_string exn)
      in
      Error msg

let load_impl = parse_and_rewrite Parse.implementation rewrite_implementation
let load_intf = parse_and_rewrite Parse.interface rewrite_interface

let parse_and_rewrite_impl ~specs ~filename = load_impl ~specs ~filename ~path:filename
let parse_and_rewrite_intf ~specs ~filename = load_intf ~specs ~filename ~path:filename

module Prepared = struct
  module Files = Map.Make (String)

  type ast =
    | Implementation of Parsetree.structure
    | Interface of Parsetree.signature

  type t = ast Files.t

  let empty = Files.empty

  let load ?(source_path = Fun.id) ~specs ~dump_source files =
    if specs = [] && not dump_source then Ok empty
    else
      List.fold_left (fun acc filename ->
        let* trees = acc in
        if Files.mem filename trees then Ok trees
        else if Filename.check_suffix filename ".mli" then
          let+ ast = load_intf ~specs ~filename:(source_path filename) ~path:filename in
          if dump_source then Format.eprintf "%a@." Pprintast.signature ast;
          Files.add filename (Interface ast) trees
        else
          let+ ast = load_impl ~specs ~filename:(source_path filename) ~path:filename in
          if dump_source then Format.eprintf "%a@." Pprintast.structure ast;
          Files.add filename (Implementation ast) trees) (Ok empty) files

  let implementation trees filename =
    match Files.find_opt filename trees with
    | Some (Implementation ast) -> Some ast
    | _ -> None

  let interface trees filename =
    match Files.find_opt filename trees with
    | Some (Interface ast) -> Some ast
    | _ -> None

  let cache_fields trees filename =
    match Files.find_opt filename trees with
    | None -> []
    | Some ast -> ["rewritten_ast", Sha256.(to_hex (string (Marshal.to_string ast [])))]
end
