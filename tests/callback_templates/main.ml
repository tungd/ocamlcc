(* Behaviour of specialized stdlib iterators. The same file runs under stock
   OCaml, so every line of output is compared with it. *)
let say fmt = Printf.printf (fmt ^^ "\n")
let show l = String.concat "," (List.map string_of_int l)
exception Stop of int

let () =
  let l = List.init 10 (fun i -> i * 3) in
  let a = Array.of_list l in
  let trace = Buffer.create 64 in
  let note x = Buffer.add_string trace (string_of_int x); Buffer.add_char trace ' ' in
  say "map %s" (show (List.map (fun x -> note x; x + 1) l));
  say "order %s" (Buffer.contents trace);
  Buffer.clear trace;
  say "mapi %s" (show (List.mapi (fun i x -> i * x) l));
  say "filter %s" (show (List.filter (fun x -> x land 1 = 0) l));
  say "filteri %s" (show (List.filteri (fun i _ -> i mod 3 = 0) l));
  say "filter_map %s" (show (List.filter_map (fun x -> if x > 9 then Some (x * 2) else None) l));
  say "fold %d" (List.fold_left (fun a x -> a + x) 0 l);
  say "fold_right %s" (show (List.fold_right (fun x r -> x :: r) l []));
  say "exists %b %b" (List.exists (fun x -> x = 9) l) (List.for_all (fun x -> x < 9) l);
  say "find %d" (List.find (fun x -> x > 10) l);
  (try ignore (List.find (fun x -> x > 100) l) with Not_found -> say "not found");
  (try List.iter (fun x -> if x > 6 then raise (Stop x) else note x) l
   with Stop n -> say "stopped %d after %s" n (Buffer.contents trace));
  (try List.iter2 (fun a b -> note (a + b)) l [ 1 ] with Invalid_argument m -> say "%s" m);
  let count = ref 0 in
  Array.iter (fun x -> count := !count + x) a;
  Array.iteri (fun i x -> count := !count + (i * x)) a;
  say "array %d %s" !count (show (Array.to_list (Array.map (fun x -> x - 1) a)));
  say "array fold %d" (Array.fold_left (fun a x -> a + x) 0 a);
  (* callbacks over floats, strings and closures keep their values alive *)
  let floats = List.map (fun x -> float_of_int x /. 2.) l in
  say "floats %.2f" (List.fold_left (fun a x -> a +. x) 0. floats);
  let strings = List.map (fun x -> string_of_int x ^ "!") l in
  say "strings %s" (List.fold_left (fun a s -> a ^ s) "" strings);
  let closures = List.map (fun x -> fun y -> x + y) l in
  say "closures %d" (List.fold_left (fun a f -> f a) 0 closures);
  say "nested %d"
    (List.fold_left (fun a r -> a + List.fold_left (fun a x -> a + x) 0 r) 0
       (List.map (fun x -> List.init x (fun i -> i)) l));
  say "sorted %s" (show (List.sort (fun a b -> compare b a) l));
  let long = List.init 20_000 (fun i -> i) in
  say "long %d" (List.length (List.map (fun x -> x + 1) (List.filter (fun x -> x land 3 <> 0) long)))
