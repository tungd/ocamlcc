type t = {
  symbol : string;
  fact : string;
  status : string;
  location : Location.t option;
  path : string option;
  caller_count : int;
  test_count : int;
}

let format_loc (loc : Location.t) =
  let p = loc.loc_start in
  Printf.sprintf "%s:%d:%d" p.pos_fname p.pos_lnum (p.pos_cnum - p.pos_bol + 1)

let format_compact t =
  let parts = ref [t.symbol; t.status] in
  if t.fact <> "" then parts := !parts @ [t.fact];
  Option.iter (fun loc -> parts := !parts @ [format_loc loc]) t.location;
  Option.iter (fun p -> if p <> "" then parts := !parts @ ["via " ^ p]) t.path;
  parts := !parts @ [Printf.sprintf "(%d callers, %d tests)" t.caller_count t.test_count];
  String.concat "  " !parts

let to_json t =
  let open Tool_json in
  object_ [
    "symbol", string t.symbol;
    "fact", string t.fact;
    "status", string t.status;
    "location", Option.fold ~none:"null" ~some:location t.location;
    "path", Option.fold ~none:"null" ~some:string t.path;
    "caller_count", int t.caller_count;
    "test_count", int t.test_count;
  ]
