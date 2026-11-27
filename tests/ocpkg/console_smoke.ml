external collect_cycles : unit -> int = "ocamlcc_arc_collect"
external live_objects : unit -> int = "ocamlcc_arc_live"

let[@inline never] render () =
  let open Console in
  let title = View.styled Style.bold (View.text "Build") in
  assert (String.contains (View.to_string ~styled:true title) '\027');
  assert (View.to_string ~styled:false title = "Build");
  let table =
    Table.view
      [ Table.column (View.text "Name"); Table.column (View.text "State") ]
      [ [ View.text "界"; View.text "Done" ] ]
  in
  let bar = Bar.horizontal ~width:8 0.5 in
  assert (View.width bar = 8);
  Panel.view ~title (View.vcat [ table; bar ]) |> View.to_string ~styled:false

let[@inline never] edit () =
  let editor = Console_input.v () in
  let _, lines = Console_input.feed editor "é界\127\r" in
  assert (lines = [ "é" ]);
  let _, _ = Console_input.feed editor "\027[A" in
  assert (Console_input.pending editor = "é")

let () =
  print_endline (render ());
  edit ();
  ignore (collect_cycles ());
  let before = live_objects () in
  for _ = 1 to 10 do
    ignore (render ());
    edit ()
  done;
  ignore (collect_cycles ());
  assert (live_objects () = before)
