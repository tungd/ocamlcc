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
  invalid "val f : int -> int (*@ r = f x requires Option.is_some x *)";

  (* Capability clauses: empty set, singleton, sorted canonical set, combined
     with value predicates, and effect-only non-scalar signatures. *)
  let cap_source = {|val accepts : int -> bool
(*@ r = accepts n
    needs {}
    ensures r = (n >= 0) *)

val now : unit -> float
(*@ r = now u needs {clock} *)

val fetch : string -> bool -> int list
(*@ r = fetch url retry needs {network, clock} *)

val iter : (int -> unit) -> int list -> unit
(*@ r = iter fn xs needs {filesystem} *)

val labeled : path:string -> int -> unit
(*@ r = labeled path n needs {filesystem} *)
|} in
  let cap_specs = ok (parse cap_source) in
  assert (List.length cap_specs = 5);
  assert (List.map canonical cap_specs = [
    "r = accepts n needs {} ensures (r = (n >= 0))";
    "r = now u needs {clock}";
    "r = fetch url retry needs {clock, network}";
    "r = iter fn xs needs {filesystem}";
    "r = labeled path n needs {filesystem}";
  ]);
  (* Canonical forms round-trip cleanly. *)
  let roundtrip =
    List.map2 (fun orig can ->
      let decl = Printf.sprintf "%s\n(*@ %s *)" orig can in
      List.map canonical (ok (parse decl)))
      ["val accepts : int -> bool";
       "val now : unit -> float";
       "val fetch : string -> bool -> int list";
       "val iter : (int -> unit) -> int list -> unit";
       "val labeled : path:string -> int -> unit"]
      (List.map canonical cap_specs)
  in
  assert (List.flatten roundtrip = List.map canonical cap_specs);
  (* Order of needs vs requires/ensures is canonicalized. *)
  let reordered =
    ok (parse "val accepts : int -> bool (*@ r = accepts n ensures r = (n >= 0) needs {} *)")
  in
  assert (canonical (List.hd reordered) = "r = accepts n needs {} ensures (r = (n >= 0))");
  (* Effect-only contracts add no runtime wrapper; mixed contracts still wrap ensures. *)
  let effect_only = ok (parse "val now : unit -> float (*@ r = now u needs {clock} *)") in
  let impl = Parse.implementation (Lexing.from_string "let now () = 0.0\nlet accepts n = n >= 0") in
  assert (ok (instrument effect_only impl) = impl);
  let mixed = ok (parse "val accepts : int -> bool (*@ r = accepts n needs {} ensures r = (n >= 0) *)") in
  let wrapped_mixed = ok (instrument mixed impl) in
  assert (wrapped_mixed <> impl);
  let mixed_src = Format.asprintf "%a" Pprintast.structure wrapped_mixed in
  assert (String.split_on_char '"' mixed_src |> List.mem "range.mli:1: accepts ensures");
  (* Invalid capability clauses and mixed value/non-scalar contracts. *)
  List.iter invalid [
    "val f : int -> int (*@ r = f x needs {gpu} *)";
    "val f : int -> int (*@ r = f x needs {clock, clock} *)";
    "val f : int -> int (*@ r = f x needs {} needs {clock} *)";
    "val f : int -> int (*@ r = f x needs {clock,} *)";
    "val f : int -> int (*@ r = f x needs *)";
    "val f : int -> int (*@ r = f needs ensures r = needs *)";
    "val f : string -> bool (*@ r = f s requires s = 0 *)";
    "val f : string -> bool (*@ r = f s ensures r = true *)";
    "val f : x:int -> int (*@ r = f x ensures r = x *)";
    "val v : int (*@ r = v needs {} *)";
    "val f : int -> int (*@ r = f a writes {a} *)";
    "val f : int array -> unit (*@ r = f a requires old (Array.get a 0) = 0 *)";
    "val f : int -> unit (*@ r = f h borrows {h} closes {h} *)";
    "val f : int -> int (*@ r = f x opens {x} *)";
  ];
  (* Region writes, disjointness, old(), and resource ownership clauses. *)
  let region_specs = ok (parse {|
    val update : int array -> int array -> int -> unit
    (*@ r = update dst src v
        ensures Array.get dst 0 = v && Array.get src 0 = old (Array.get src 0)
        requires Array.length dst > 0 && Array.length src > 0 && Array.disjoint dst src
        writes {dst} *)

    val open_handle : string -> in_channel
    (*@ h = open_handle p opens {h} *)

    val use_handle : in_channel -> int
    (*@ n = use_handle h borrows {h} *)

    val close_handle : in_channel -> unit
    (*@ u = close_handle h closes {h} *)

    val compat_param : int -> int
    (*@ r = compat_param writes ensures r = writes *)
  |}) in
  assert (List.map canonical region_specs = [
    "r = update dst src v writes {dst} requires ((((Array.length dst) > 0) && ((Array.length src) > 0)) && (Array.disjoint dst src)) ensures (((Array.get dst 0) = v) && ((Array.get src 0) = (old (Array.get src 0))))";
    "h = open_handle p opens {h}";
    "n = use_handle h borrows {h}";
    "u = close_handle h closes {h}";
    "r = compat_param writes ensures (r = writes)";
  ]);
  let region_impl = Parse.implementation (Lexing.from_string "let update dst src v = dst.(0) <- v") in
  let region_wrapped = ok (instrument [List.hd region_specs] region_impl) in
  let region_src = Format.asprintf "%a" Pprintast.structure region_wrapped in
  let has_str needle =
    match Str.search_forward (Str.regexp_string needle) region_src 0 with
    | _ -> true
    | exception Not_found -> false
  in
  assert (has_str "Stdlib.Array.copy");
  assert (has_str "!=");
  assert (has_str "update ensures");
  (* Resource-only contract does not emit a wrapper. *)
  let res_impl = Parse.implementation (Lexing.from_string "let open_handle p = open_in p") in
  assert (ok (instrument [List.nth region_specs 1] res_impl) = res_impl)
