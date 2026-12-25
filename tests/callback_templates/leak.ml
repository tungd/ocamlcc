external live : unit -> int = "ocamlcc_arc_live"
exception Stop
let work n =
  let l = List.init 50 (fun i -> string_of_int (i + n)) in
  let r = ref [] in
  List.iter (fun s -> r := (s ^ "x") :: !r) l;
  let kept = List.filter (fun s -> String.length s > 2) !r in
  let lengths = List.map (fun s -> String.length s + n) kept in
  (try List.iter (fun s -> if String.length s > 2 then raise Stop) l with Stop -> ());
  (try ignore (List.map (fun s -> if s = "40x" then raise Stop else s ^ "y") !r) with Stop -> ());
  List.fold_left (fun a x -> a + x) 0 lengths
let () =
  ignore (Sys.opaque_identity (work 1));
  let before = live () in
  for i = 1 to 200 do ignore (Sys.opaque_identity (work i)) done;
  let after = live () in
  if after <> before then (Printf.printf "leaked %d blocks\n" (after - before); exit 1)
