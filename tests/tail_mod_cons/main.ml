(* Constructions in tail position use constant stack. The same file runs under
   stock OCaml, and the output is compared. *)
let say fmt = Printf.printf (fmt ^^ "\n%!")
let deep = 1_000_000
let sum l = List.fold_left (fun a x -> a + x) 0 l
let is_even x = x land 1 = 0
let opaque = Sys.opaque_identity

type tree = Leaf | Node of { label : int; mutable seen : bool; next : tree } | Pair of tree * int
type item = { key : string; rest : item option }

let[@tail_mod_cons] rec chain n = function
  | 0 -> Leaf
  | i when i land 1 = 0 -> Node { label = i; seen = false; next = chain n (i - 1) }
  | i -> Pair (chain n (i - 1), n)
let rec length acc = function
  | Leaf -> acc | Node { next; label; _ } -> length (acc + label) next
  | Pair (t, k) -> length (acc + k) t

(* two cells for each step, a branch without a cell, and a call that leaves *)
let[@tail_mod_cons] rec double = function
  | [] -> [ -1 ]
  | x :: l when x mod 3 = 0 -> double l
  | x :: l when x = 999_998 -> 7 :: x :: List.map (fun x -> x) l
  | x :: l -> x :: (x * 2) :: double l

let[@tail_mod_cons] rec evens = function [] -> [] | x :: l -> x :: odds l
and[@tail_mod_cons] odds = function [] -> [] | _ :: l -> evens l

let[@tail_mod_cons] rec items i =
  if i = 0 then None else Some { key = string_of_int i; rest = items (i - 1) }
let rec keys acc = function None -> acc | Some { key; rest } -> keys (acc + String.length key) rest

type _ Effect.t += Ask : int Effect.t

let () =
  let l = List.init deep (fun i -> i) in
  say "map %d" (sum (List.map (fun x -> x + 1) l));
  say "map opaque %d" (sum (List.map (opaque (fun x -> x + 1)) l));
  say "mapi %d" (sum (List.mapi (fun i x -> i - x) l));
  say "map2 %d" (sum (List.map2 (fun a b -> a - b) l l));
  say "append %d" (sum (l @ l));
  say "filter %d" (sum (List.filter is_even l));
  say "filteri %d" (sum (List.filteri (fun i _ -> is_even i) l));
  say "filter_map %d" (sum (List.filter_map (fun x -> if is_even x then Some x else None) l));
  say "concat_map %d" (sum (List.concat_map (fun x -> [ x; 1 ]) l));
  say "take %d" (sum (List.take 900_000 l));
  say "strings %d" (List.fold_left (fun a s -> a + String.length s) 0 (List.map string_of_int l));
  say "shared %d" (sum l);
  say "chain %d" (length 0 (chain 3 deep));
  say "double %d" (sum (double l));
  say "evens %d" (sum (evens l));
  say "items %d" (keys 0 (items deep));
  say "in a domain %d" (Domain.join (Domain.spawn (fun () -> sum (List.map (fun x -> x + 1) l))));
  let ask x = if x mod 100_000 = 0 then x + Effect.perform Ask else x in
  say "suspended %d" (try sum (List.map ask l) with effect Ask, k -> Effect.Deep.continue k 1);
  (* order of effects and an exception half way *)
  let seen = Buffer.create 16 in
  (try ignore (List.map (fun x -> Buffer.add_string seen (string_of_int x); if x = 4 then raise Exit; x) l)
   with Exit -> say "raised after %s" (Buffer.contents seen))
