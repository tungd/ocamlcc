let string text =
  let out = Buffer.create (String.length text + 2) in
  Buffer.add_char out '"';
  let rec loop i =
    if i < String.length text then begin
      let d = String.get_utf_8_uchar text i in
      let c = Uchar.utf_decode_uchar d in
      (match Uchar.to_int c with
       | 34 | 92 -> Buffer.add_char out '\\'; Buffer.add_utf_8_uchar out c
       | n when n < 32 -> Printf.bprintf out "\\u%04x" n
       | _ -> Buffer.add_utf_8_uchar out c);
      loop (i + Uchar.utf_decode_length d)
    end
  in
  loop 0;
  Buffer.add_char out '"';
  Buffer.contents out

let int = string_of_int
let list f xs = "[" ^ String.concat "," (List.map f xs) ^ "]"

let object_ fields =
  let field (key, value) = string key ^ ":" ^ value in
  "{" ^ String.concat "," (List.map field fields) ^ "}"

let location (loc : Location.t) =
  let position (p : Lexing.position) =
    object_ ["line", int p.pos_lnum; "column", int (p.pos_cnum - p.pos_bol)]
  in
  object_ ["file", string loc.loc_start.pos_fname;
           "start", position loc.loc_start; "end", position loc.loc_end]
