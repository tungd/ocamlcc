(* Module-level values live until exit, so using one must not write its count.
   What a mutable field holds is not such a value. *)
external refcount : 'a -> int = "probe_refcount"
external live : unit -> int = "ocamlcc_arc_live"

let permanent name value = if refcount value <> -1 then failwith (name ^ " is counted")
let counted name value = if refcount value = -1 then failwith (name ^ " is never freed")

module Map = Map.Make (Int)
let table = Map.add 1 (String.make 3 'x') Map.empty
let pair = Sys.opaque_identity (String.make 4 'p', String.make 4 'q')
type state = { mutable name : string; tags : string list }
let state = { name = String.make 6 'n'; tags = List.map string_of_int [7; 8] }
let hook = let text = String.make 7 'h' in fun () -> text
let hooks = Array.make 2 (String.make 8 'k')

let find key = Map.find key table

let check_permanent () =
  permanent "table" table;
  permanent "Map.find" Map.find;
  permanent "pair" pair;
  (let left, _ = pair in permanent "left of pair" left);
  permanent "state" state;
  permanent "state.tags" state.tags;
  permanent "hook" hook;
  permanent "hook's capture" (hook ());
  permanent "Shared.words" Shared.words;
  permanent "Shared.order" Shared.order;
  permanent "Shared.Ints.sort" Shared.Ints.sort;
  permanent "Shared.latest" Shared.latest

let check_counted () =
  counted "state.name" state.name;
  counted "!Shared.latest" !Shared.latest;
  counted "hooks.(0)" hooks.(0);
  counted "a found value" (find 1)

let churn () =
  for i = 1 to 1000 do
    state.name <- string_of_int i;
    Shared.latest := string_of_int i;
    hooks.(i land 1) <- string_of_int i;
    assert (find 1 = "xxx");
    assert (Shared.Ints.sort [i; 1] = [1; i])
  done

let check_ids () =
  let id () = Oo.id (object end) in
  let first = id () in
  for i = 1 to 100 do ignore (Sys.opaque_identity (string_of_int i)) done;
  if id () <> first + 1 then failwith "string_of_int takes a global id"

(* Published while another thread runs. *)
let reader = Domain.spawn (fun () -> let n = ref 0 in for _ = 1 to 100_000 do n := !n + String.length (find 1) done; !n)
let late = List.map string_of_int [1; 2; 3]
let late_pair = Sys.opaque_identity (String.make 4 'l', String.make 4 'r')
let check_late () =
  permanent "late_pair" late_pair;
  let left, _ = late_pair in
  permanent "left of late_pair" left
let () =
  assert (Domain.join reader = 300_000 && List.length late = 3);
  check_late ()

let () =
  check_permanent ();
  check_counted ();
  churn ();
  let before = live () in
  churn ();
  if live () <> before then failwith "replaced values leak";
  Gc.full_major ();
  assert (find 1 = "xxx" && hook () = "hhhhhhh" && Shared.words = ["1"; "2"; "3"]);
  check_ids ();
  print_endline "module-level values: PASS"
