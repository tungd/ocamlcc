external live : unit -> int = "ocamlcc_arc_live"
let[@tail_mod_cons] rec copy f = function [] -> [] | x :: l -> let y = f x in y :: copy f l
let work () =
  let l = List.init 100 string_of_int in
  let r = copy (fun s -> s ^ "!") l in
  let kept = List.filter (fun s -> String.length s > 2) (r @ l) in
  (try ignore (copy (fun s -> if s = "50" then raise Exit else s ^ "?") l) with Exit -> ());
  (try ignore (List.map (Sys.opaque_identity (fun s -> if s = "50" then raise Exit else s ^ "?")) l)
   with Exit -> ());
  List.length kept
let () =
  ignore (Sys.opaque_identity (work ()));
  let before = live () in
  for _ = 1 to 100 do ignore (Sys.opaque_identity (work ())) done;
  let after = live () in
  if after <> before then (Printf.printf "leaked %d blocks\n" (after - before); exit 1)
