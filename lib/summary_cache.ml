open Sys_util
open Result_syntax

type entry = {
  status : string;
  reason : string;
  via : string list;
  forbidden : string list;
  unknowns : string list;
  assumptions : string list;
}

type t = {
  dir : string;
  manifest : string;
}

(* Bump when a verdict can change for the same definition. *)
let analysis_version = "v2"

let create ~root =
  io_result (fun () ->
    let* cache = Target.cache_dir () in
    let dir = Filename.concat cache "summary" in
    mkdir_p dir;
    let manifest_dir = Filename.concat root ".ocpkg/cache/summary" in
    mkdir_p manifest_dir;
    Ok { dir; manifest = Filename.concat manifest_dir "manifest.txt" })

let key ~target_bits ~symbol ~contract ~body_digest ~imports_digest =
  let payload =
    String.concat "\n" [
      "version=" ^ analysis_version;
      "bits=" ^ string_of_int target_bits;
      "symbol=" ^ symbol;
      "contract=" ^ contract;
      "body=" ^ body_digest;
      "imports=" ^ imports_digest;
    ]
  in
  Sha256.to_hex (Sha256.string payload)

let path t k = Filename.concat t.dir (k ^ ".sum")

let encode_list items =
  String.concat "\t" (List.map String.escaped items)

let decode_list s =
  if s = "" then []
  else List.map Scanf.unescaped (String.split_on_char '\t' s)

let serialize e =
  String.concat "\n" [
    "v=" ^ analysis_version;
    "status=" ^ String.escaped e.status;
    "reason=" ^ String.escaped e.reason;
    "via=" ^ encode_list e.via;
    "forbidden=" ^ encode_list e.forbidden;
    "unknowns=" ^ encode_list e.unknowns;
    "assumptions=" ^ encode_list e.assumptions;
  ] ^ "\n"

let deserialize text =
  let tbl = Hashtbl.create 8 in
  List.iter (fun line ->
    match String.index_opt line '=' with
    | None -> ()
    | Some i ->
        let k = String.sub line 0 i in
        let v = String.sub line (i + 1) (String.length line - i - 1) in
        Hashtbl.replace tbl k v) (String.split_on_char '\n' text);
  match Hashtbl.find_opt tbl "v", Hashtbl.find_opt tbl "status", Hashtbl.find_opt tbl "reason" with
  | Some v, Some st, Some r when v = analysis_version ->
      let list_field name =
        match Hashtbl.find_opt tbl name with
        | Some raw -> decode_list raw
        | None -> []
      in
      (try
         Some {
           status = Scanf.unescaped st;
           reason = Scanf.unescaped r;
           via = list_field "via";
           forbidden = list_field "forbidden";
           unknowns = list_field "unknowns";
           assumptions = list_field "assumptions";
         }
       with Scanf.Scan_failure _ | End_of_file -> None)
  | _ -> None

let record_manifest t k =
  let existing = if Sys.file_exists t.manifest then read_file t.manifest else "" in
  let lines = String.split_on_char '\n' existing |> List.filter ((<>) "") in
  if not (List.mem k lines) then
    let next = String.concat "\n" (k :: lines) ^ "\n" in
    write_if_changed t.manifest next

let lookup t ~key =
  let file = path t key in
  if not (Sys.file_exists file) then None
  else
    match deserialize (read_file file) with
    | Some _ as hit ->
        record_manifest t key;
        hit
    | None -> None

let store t ~key entry =
  let file = path t key in
  let tmp, oc = Filename.open_temp_file ~temp_dir:t.dir ".sum-" ".tmp" in
  Fun.protect ~finally:(fun () ->
    (try close_out_noerr oc with _ -> ());
    if Sys.file_exists tmp then try Sys.remove tmp with Sys_error _ -> ()) (fun () ->
      output_string oc (serialize entry);
      close_out oc;
      Unix.rename tmp file);
  record_manifest t key
