type t = string

external sha256_string : string -> string = "ocamlcc_sha256_string"
external sha256_file : string -> (string, string) result = "ocamlcc_sha256_file"

let of_hex text =
  if String.length text = 64
     && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) text
  then Ok text
  else Error ("invalid SHA-256 digest: " ^ text)

let to_hex x = x
let equal = String.equal

let string = sha256_string
let file = sha256_file

let protect_io f =
  try Ok (f ()) with
  | Sys_error msg | Failure msg -> Error msg
  | Unix.Unix_error (error, operation, path) ->
      Error (Printf.sprintf "%s %s: %s" operation path (Unix.error_message error))

let decode_filename path index =
  let decoded = String.get_utf_8_uchar path index in
  if Uchar.utf_decode_is_valid decoded then
    Uchar.to_int (Uchar.utf_decode_uchar decoded), Uchar.utf_decode_length decoded
  else
    (* Match Python's filesystem surrogate escapes for invalid UTF-8 bytes. *)
    0xdc00 + Char.code path.[index], 1

let compare_names left right =
  let rec compare_at i j =
    if i = String.length left then
      if j = String.length right then 0 else -1
    else if j = String.length right then 1
    else
      let a, width_a = decode_filename left i in
      let b, width_b = decode_filename right j in
      if a = b then compare_at (i + width_a) (j + width_b)
      else Int.compare a b
  in
  compare_at 0 0

let add_json_path buffer path =
  let rec encode i =
    if i < String.length path then begin
      let code, width = decode_filename path i in
      (match code with
      | 0x22 -> Buffer.add_string buffer "\\\""
      | 0x5c -> Buffer.add_string buffer "\\\\"
      | 8 -> Buffer.add_string buffer "\\b"
      | 9 -> Buffer.add_string buffer "\\t"
      | 10 -> Buffer.add_string buffer "\\n"
      | 12 -> Buffer.add_string buffer "\\f"
      | 13 -> Buffer.add_string buffer "\\r"
      | code when code >= 32 && code < 127 -> Buffer.add_char buffer (Char.chr code)
      | code when code <= 0xffff -> Printf.bprintf buffer "\\u%04x" code
      | code ->
          let supplementary = code - 0x10000 in
          Printf.bprintf buffer "\\u%04x\\u%04x" (0xd800 + (supplementary lsr 10))
            (0xdc00 + (supplementary land 0x3ff)));
      encode (i + width)
    end
  in
  Buffer.add_char buffer '"';
  encode 0;
  Buffer.add_char buffer '"'

let tree_hash ?(file = file) root =
  protect_io (fun () ->
    if (Unix.lstat root).st_kind <> Unix.S_DIR then failwith ("not a source directory: " ^ root);
    let manifest = Buffer.create 1024 in
    Buffer.add_char manifest '[';
    let first = ref true in
    let rec walk prefix path =
      let entries = Sys.readdir path in
      Array.sort compare_names entries;
      Array.iter (fun name ->
        let relative = prefix ^ name in
        let full_path = Filename.concat path name in
        let stat = Unix.lstat full_path in
        match stat.st_kind with
        | Unix.S_DIR -> walk (relative ^ "/") full_path
        | Unix.S_REG ->
            if !first then first := false else Buffer.add_char manifest ',';
            Buffer.add_char manifest '[';
            add_json_path manifest relative;
            let digest = match file full_path with
              | Ok digest -> digest
              | Error message -> failwith message in
            Printf.bprintf manifest ",%b,\"%s\"]" (stat.st_perm land 0o111 <> 0) digest
        | _ -> failwith ("unsupported source entry: " ^ full_path)
      ) entries
    in
    walk "" root;
    Buffer.add_char manifest ']';
    string (Buffer.contents manifest))
