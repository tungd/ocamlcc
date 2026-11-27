external collect_cycles : unit -> int = "ocamlcc_arc_collect"
external live_objects : unit -> int = "ocamlcc_arc_live"

let pattern = Str.regexp "\\(match\\)"

let[@inline never] search () =
  assert (Str.string_match pattern "match" 0);
  assert (Str.matched_group 1 "match" = "match");
  assert (not (Str.string_match pattern "absent" 0));
  assert (not (Str.string_partial_match pattern "absent" 0));
  (try ignore (Str.search_forward pattern "absent" 0); assert false
   with Not_found -> ());
  (try ignore (Str.search_backward pattern "absent" 6); assert false
   with Not_found -> ());
  assert (Str.search_forward pattern "a match" 0 = 2);
  assert (Str.matched_group 1 "a match" = "match");
  assert (not (Str.string_match pattern "" 0))

let () =
  search ();
  ignore (collect_cycles ());
  let before = live_objects () in
  for _ = 1 to 100 do search () done;
  ignore (collect_cycles ());
  let after = live_objects () in
  Printf.printf "Str live objects before=%d after=%d\n%!" before after;
  assert (after = before)
