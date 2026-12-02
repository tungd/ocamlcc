let compile source =
  let filename = Filename.temp_file "embedded" ".ml" in
  Fun.protect ~finally:(fun () -> Sys.remove filename) (fun () ->
    Out_channel.with_open_text filename (fun out -> output_string out source);
    Pipeline.compile_embedded_file (Pipeline.Request.create ~filename ~modname:"Probe"))

let expect_success source =
  match compile source with
  | Ok output -> output
  | Error message -> failwith message

let expect_error source expected =
  match compile source with
  | Error message when String.equal message expected -> ()
  | Error message -> failwith ("unexpected diagnostic: " ^ message)
  | Ok _ -> failwith ("unexpectedly compiled: " ^ source)

let contains ~needle haystack =
  let n = String.length needle and h = String.length haystack in
  let rec loop i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else loop (i + 1)
  in
  loop 0

let () =
  ignore (expect_success "let min () = -1073741824 let max () = 1073741823");
  let expected = "embedded C does not support integer literal outside the signed 31-bit range" in
  expect_error "let run () = 1073741824" expected;
  expect_error "let run () = -1073741825" expected;
  expect_error "let run () = 4294967296" expected;
  (* Perceus in-place reuse: DropReuse + AllocReuse *)
  let reuse_out = expect_success {|
    type t = { low : int; high : int; active : bool }
    external ( > ) : int -> int -> bool = "%gtint"
    external ( >= ) : int -> int -> bool = "%geint"
    let step state sample =
      let active = if state.active then sample > state.low else sample >= state.high in
      { state with active }, active
  |} in
  if not (contains ~needle:"ocamlcc_embedded_drop_reuse" reuse_out.source) then
    failwith "expected ocamlcc_embedded_drop_reuse in generated C";
  if not (contains ~needle:"ocamlcc_embedded_alloc_reuse" reuse_out.source) then
    failwith "expected ocamlcc_embedded_alloc_reuse in generated C";
  (* Variants / ADTs, Switch, and StaticCatch / StaticRaise (or-patterns & wildcards) *)
  let adt_out = expect_success {|
    type cmd =
      | Idle
      | Reset
      | Set of int
      | Range of int * int
    external ( + ) : int -> int -> int = "%addint"
    let eval cmd acc =
      match cmd with
      | Idle | Reset -> acc
      | Set x -> acc + x
      | Range (lo, hi) -> acc + lo + hi
    let make_range lo hi = Range (lo, hi)
  |} in
  if not (contains ~needle:"ocamlcc_embedded_tag" adt_out.source) then
    failwith "expected ocamlcc_embedded_tag in generated C";
  (* Full 31-bit integer/boolean primitives and self-tail recursion *)
  let ops_out = expect_success {|
    external ( + ) : int -> int -> int = "%addint"
    external ( - ) : int -> int -> int = "%subint"
    external ( * ) : int -> int -> int = "%mulint"
    external ( / ) : int -> int -> int = "%divint"
    external ( mod ) : int -> int -> int = "%modint"
    external ( land ) : int -> int -> int = "%andint"
    external ( lor ) : int -> int -> int = "%orint"
    external ( lxor ) : int -> int -> int = "%xorint"
    external ( lsl ) : int -> int -> int = "%lslint"
    external ( lsr ) : int -> int -> int = "%lsrint"
    external ( asr ) : int -> int -> int = "%asrint"
    external ( ~- ) : int -> int = "%negint"
    external not : bool -> bool = "%boolnot"
    external compare : int -> int -> int = "%compare"
    external ( <= ) : int -> int -> bool = "%leint"
    let arith a b =
      let s = (a - b) * (a + 1) in
      let q = s / (b lor 1) in
      let r = s mod (b lor 1) in
      let m = ((q land 255) lxor (r lsl 2)) lsr 1 in
      let k = (-m) asr 1 in
      let c = compare a b in
      if not (a <= b) then k + c else k - c
    let rec sum_to n acc =
      if n <= 0 then acc else sum_to (n - 1) (acc + n)
  |} in
  if not (contains ~needle:"for (;;)" ops_out.source) then
    failwith "expected for (;;) self-tail loop in generated C";
  (* Non-tail recursion must be rejected *)
  expect_error {|
    external ( + ) : int -> int -> int = "%addint"
    external ( - ) : int -> int -> int = "%subint"
    external ( <= ) : int -> int -> bool = "%leint"
    let rec fact n = if n <= 1 then 1 else n + fact (n - 1)
  |} "embedded C does not support computation";
  (* Determinism: repeated compilation produces identical C and header *)
  let det1 = expect_success "external ( + ) : int -> int -> int = \"%addint\" let f x = x + 1" in
  let det2 = expect_success "external ( + ) : int -> int -> int = \"%addint\" let f x = x + 1" in
  if det1.source <> det2.source || det1.header <> det2.header then
    failwith "embedded C output is not deterministic"
