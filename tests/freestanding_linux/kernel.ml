external opaque : 'a -> 'a = "%opaque"
external add : int -> int -> int = "%addint"
external ( = ) : int -> int -> bool = "%equal"
external raise : exn -> 'a = "%raise"
external live : unit -> int = "ocamlcc_arc_live"

exception Wrong_result

let run n =
  let pair = opaque (n, n) in
  let read = opaque (fun () -> let a, b = pair in add a b) in
  read ()

let () =
  let before = live () in
  let result = run 21 in
  match result with
  | 42 when live () = before -> ()
  | _ -> raise Wrong_result
