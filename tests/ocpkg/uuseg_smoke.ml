let clusters text =
  Uuseg_string.fold_utf_8 `Grapheme_cluster
    (fun segments segment -> segment :: segments)
    [] text
  |> List.rev

let () =
  assert (clusters "" = []);
  assert (clusters "é界👩‍💻" = [ "é"; "界"; "👩‍💻" ]);
  print_endline "uuseg grapheme clusters: PASS"
