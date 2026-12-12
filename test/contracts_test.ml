open Contracts

let parse = parse ~filename:"range.mli"
let ok = function Ok x -> x | Error message -> failwith message

let midpoint = {|val midpoint : int -> int -> int
(*@ r = midpoint low high
    requires 0 <= low <= high
    ensures low <= r <= high
    ensures r - low = (high - low) / 2
*)
|}

let () =
  match ok (parse midpoint) with
  | [{ name="midpoint"; args=["low",Int;"high",Int]; result="r"; returns=Int;
       requires=[{expr=Bin (And, Bin (Le, Integer 0, Var "low"), Bin (Le, Var "low", Var "high")); loc}];
       ensures=[_;{expr=Bin (Eq, Bin (Sub, Var "r", Var "low"),
                                  Bin (Div, Bin (Sub, Var "high", Var "low"), Integer 2)); _}]; _ }] ->
      assert (loc.loc_start.pos_lnum = 3 && loc.loc_start.pos_fname = "range.mli")
  | _ -> failwith "midpoint contract"

let () =
  let render source = List.map canonical (ok (parse source)) in
  let reflowed = {|(** Ignore (*@ r = dummy x requires false *) and strings. *)
val midpoint : int -> int -> int
(*@ r = midpoint low high requires 0 <= low && low <= high
    ensures low <= r && r <= high ensures (r - low) = ((high - low) / 2) *)
|} in
  let weaker = "val midpoint : int -> int -> int\n(*@ r = midpoint low high requires 0 <= low <= high ensures low <= r <= high *)" in
  assert (render midpoint = render reflowed);
  assert (render midpoint <> render weaker);
  assert (render ("val midpoint : int -> int -> int\n(*@ " ^ List.hd (render midpoint) ^ " *)")
          = render midpoint)

let invalid source =
  match parse source with
  | Error why when String.starts_with ~prefix:"range.mli:" why -> ()
  | Error why -> failwith ("missing location in " ^ why)
  | Ok _ -> failwith ("invalid contract accepted in " ^ source)

let () =
  List.iter (fun clause -> invalid ("val f : int -> int\n(*@ r = f x " ^ clause ^ " *)"))
    ["requires r > 0"; "requires missing"; "requires x"; "ensures r && true";
     "ensures x + true = r"; "ensures x = (r = 2)"; "requires true trailing";
     "ensures r = 1 * 2 junk"; "ensures Array.length x = r"; "requires";
     "requires x >= 0 ensures"; "ensures r = 10L"];
  List.iter invalid
    ["(*@ r = f x ensures r = x *) val f : int -> int";
     "val f : int -> int (*@ r = other x ensures true *)";
     "val f : int -> int (*@ r = f r ensures true *)";
     "val f : int -> int -> int (*@ r = f x x ensures true *)";
     "val f : int -> int (*@ r = f x ensures true *) (*@ r = f x ensures false *)";
     "val f : int -> int (*@ r = f x ensures true *) val f : bool -> bool"]

let () =
  let implementation = Parse.implementation (Lexing.from_string "let midpoint x y = (x+y)/2") in
  assert (ok (instrument [] implementation) = implementation);
  let wrapped = ok (instrument (ok (parse midpoint)) implementation) in
  let source = Format.asprintf "%a" Pprintast.structure wrapped in
  let check needle =
    if not (String.split_on_char '"' source |> List.mem needle) then failwith needle
  in
  check "range.mli:3: midpoint requires";
  check "range.mli:4: midpoint ensures";
  check "range.mli:5: midpoint ensures (arithmetic overflow)"

let () =
  let source = {|val resolve : int option -> int
(*@ r = resolve x
    ensures Option.is_some x -> r = Option.get x
    ensures not (Option.is_some x) -> r = 0 *)

val decide : bool -> bool option
(*@ r = decide b ensures Option.is_some r && Option.get r = b *)
|} in
  let specs = ok (parse source) in
  assert (List.map (fun c -> c.name) specs = ["resolve";"decide"]);
  let first = canonical (List.hd specs) in
  assert (first = "r = resolve x ensures ((Option.is_some x) -> (r = (Option.get x))) ensures ((not (Option.is_some x)) -> (r = 0))");
  invalid "val f : bool option -> int (*@ r = f x ensures Option.get x = r *)";
  invalid "val f : int -> int (*@ r = f x requires Option.is_some x *)"
