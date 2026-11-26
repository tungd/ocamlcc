type t = { base : Matrix.Ansi.Style.t; overlays : (string, Matrix.Ansi.Style.t) Hashtbl.t }

let make ~base mappings =
  let overlays = Hashtbl.create (List.length mappings) in
  List.iter
    (fun (group, style) -> Hashtbl.replace overlays group style)
    mappings;
  { base; overlays }

let rec resolve_overlay t group =
  match Hashtbl.find_opt t.overlays group with
  | Some overlay -> overlay
  | None -> (
      match String.rindex_opt group '.' with
      | Some i -> resolve_overlay t (String.sub group 0 i)
      | None -> Matrix.Ansi.Style.default)

let resolve t group =
  Matrix.Ansi.Style.merge ~base:t.base ~overlay:(resolve_overlay t group)

let default =
  let base = Matrix.Ansi.Style.default in
  make ~base
    [
      ( "comment",
        Matrix.Ansi.Style.make ~italic:true ~fg:(Matrix.Ansi.Color.grayscale ~level:12) () );
      ( "keyword",
        Matrix.Ansi.Style.make ~bold:true ~fg:(Matrix.Ansi.Color.of_rgb 255 151 0) () );
      ("string", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 229 192 123) ());
      ("number", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 209 154 102) ());
      ("function", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 97 175 239) ());
      ("type", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 86 182 194) ());
      ("variable", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 224 108 117) ());
      ("operator", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 255 151 0) ());
      ("punctuation", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.grayscale ~level:16) ());
      ("constant", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 209 154 102) ());
      ("tag", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 224 108 117) ());
      ("attribute", Matrix.Ansi.Style.make ~fg:(Matrix.Ansi.Color.of_rgb 229 192 123) ());
    ]

let base t = t.base
