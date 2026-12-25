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

let test_import_after_alias () =
  let get = function Ok value -> value | Error msg -> failwith msg in
  Sys_util.with_temp_dir "embedded-import-" (fun dir ->
    let provider = Filename.concat dir "provider.mli" in
    Sys_util.write_file provider {|
      external identity : int -> int = "%identity"
      val first : int -> int
      module Local : sig end
      module Alias = Local
      val second : int -> int
    |};
    let request = Pipeline.Request.create ~filename:provider ~modname:"Provider" in
    ignore (get (Pipeline.compile_interface_file { request with nostdlib = true; nopervasives = true }));
    let consumer = Filename.concat dir "consumer.ml" in
    Sys_util.write_file consumer "let run n = Provider.second (Provider.identity n)";
    let request = Pipeline.Request.create ~filename:consumer ~modname:"Consumer" in
    let output = get (Pipeline.compile_embedded_file { request with include_dirs = [dir] }) in
    let needle = Embedded_c.exported_symbol "Provider" "second" ^ "(" in
    if not (contains ~needle output.source) then
      failwith "expected the imported function after the module alias")

let () =
  test_import_after_alias ();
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
  let walk = expect_success {|
    type tree = Leaf | Node of tree * int * tree
    let rec seek choose = function
      | Leaf -> 0
      | Node (l, k, r) -> if choose k then seek choose l else seek choose r
  |} in
  if not (contains ~needle:"for (;;)" walk.source) then
    failwith "expected embedded tree traversal to remain a tail loop";
  (* Non-tail recursion must be rejected *)
  expect_error {|
    external ( + ) : int -> int -> int = "%addint"
    external ( - ) : int -> int -> int = "%subint"
    external ( <= ) : int -> int -> bool = "%leint"
    let rec fact n = if n <= 1 then 1 else n + fact (n - 1)
  |} "embedded C does not support computation";
  (* Flash-resident constants (.rodata): top-level constant records, variants,
     arrays, strings, and char literals with zero arena allocations. *)
  let const_out = expect_success {|
    type keycode =
      | KC of int
      | MO of int
      | Trans
    type cfg = { rows : int; cols : int; name : string }
    external ( + ) : int -> int -> int = "%addint"
    external array_get : 'a array -> int -> 'a = "%array_safe_get"
    external array_len : 'a array -> int = "%array_length"
    external string_get : string -> int -> char = "%string_safe_get"
    external string_len : string -> int = "%string_length"
    external char_code : char -> int = "%identity"
    external ( = ) : char -> char -> bool = "%eq"
    let default_cfg = { rows = 4; cols = 12; name = "planck" }
    let keymap = [| KC 4; KC 5; MO 1; Trans |]
    let lookup i = array_get keymap i
    let map_len () = array_len keymap
    let cfg_byte i = char_code (string_get default_cfg.name i)
    let cfg_name_len () = string_len default_cfg.name
    let is_a c = c = 'a'
  |} in
  if not (contains ~needle:"static const" const_out.source) then
    failwith "expected static const .rodata definitions in generated C";
  if not (contains ~needle:"OCAMLCC_EMBEDDED_CONST_PTR" const_out.source) then
    failwith "expected OCAMLCC_EMBEDDED_CONST_PTR in generated C";
  (* Multi-module embedded compilation: Keycode (--emit-cmi) -> Keymap *)
  let tmpdir = Filename.temp_file "embedded_mm" "" in
  Sys.remove tmpdir;
  Unix.mkdir tmpdir 0o700;
  Fun.protect ~finally:(fun () ->
    Array.iter (fun f -> Sys.remove (Filename.concat tmpdir f)) (Sys.readdir tmpdir);
    Unix.rmdir tmpdir) (fun () ->
    let kc_ml = Filename.concat tmpdir "keycode.ml" in
    let km_ml = Filename.concat tmpdir "keymap.ml" in
    Out_channel.with_open_text kc_ml (fun out ->
      output_string out {|
        type key = KC of int | MO of int | Trans
        external ( + ) : int -> int -> int = "%addint"
        let default_key = KC 4
        let code_of k =
          match k with
          | KC c -> c
          | MO l -> l + 100
          | Trans -> 0
      |});
    Out_channel.with_open_text km_ml (fun out ->
      output_string out {|
        external ( + ) : int -> int -> int = "%addint"
        let eval_default bonus = Keycode.code_of Keycode.default_key + bonus
      |});
    let kc_req = {
      (Pipeline.Request.create ~filename:kc_ml ~modname:"Keycode") with
      emit_cmi = true;
      output_prefix = Some (Filename.concat tmpdir "keycode");
    } in
    (match Pipeline.compile_embedded_file kc_req with
    | Ok _ -> ()
    | Error msg -> failwith ("Keycode compile failed: " ^ msg));
    let km_req = {
      (Pipeline.Request.create ~filename:km_ml ~modname:"Keymap") with
      include_dirs = [tmpdir];
    } in
    let km_out =
      match Pipeline.compile_embedded_file km_req with
      | Ok o -> o
      | Error msg -> failwith ("Keymap compile failed: " ^ msg)
    in
    if not (contains ~needle:"extern ocamlcc_embedded_value ocamlcc_embedded_Keycode_code_5fof(" km_out.source) then
      failwith "expected extern declaration for Keycode.code_of";
    if not (contains ~needle:"extern ocamlcc_embedded_value ocamlcc_embedded_Keycode_default_5fkey(void);" km_out.source) then
      failwith "expected extern declaration for Keycode.default_key");
  (* Mutable state: mutable record fields, ref, mutable arrays, bytes, and for/while loops *)
  let mut_out = expect_success {|
    type counter = { mutable count : int; limit : int }
    type 'a ref = { mutable contents : 'a }
    external ( + ) : int -> int -> int = "%addint"
    external ( < ) : int -> int -> bool = "%ltint"
    external array_get : 'a array -> int -> 'a = "%array_safe_get"
    external array_set : 'a array -> int -> 'a -> unit = "%array_safe_set"
    external bytes_create : int -> bytes = "caml_create_bytes"
    external bytes_set : bytes -> int -> char -> unit = "%bytes_safe_set"
    external bytes_get : bytes -> int -> char = "%bytes_safe_get"
    external bytes_len : bytes -> int = "%bytes_length"
    external char_of_int : int -> char = "%identity"
    external int_of_char : char -> int = "%identity"
    let bump c =
      if c.count < c.limit then c.count <- c.count + 1;
      c.count
    let make_counter limit = { count = 0; limit }
    let sum_array n =
      let a = [| 1; 2; 3; 4 |] in
      let acc = { contents = 0 } in
      for i = 0 to n do
        array_set a i (array_get a i + 1);
        acc.contents <- acc.contents + array_get a i
      done;
      acc.contents
    let build_hid_report mods k0 k1 =
      let b = bytes_create 8 in
      bytes_set b 0 (char_of_int mods);
      bytes_set b 2 (char_of_int k0);
      bytes_set b 3 (char_of_int k1);
      int_of_char (bytes_get b 0) + int_of_char (bytes_get b 2) + int_of_char (bytes_get b 3) + bytes_len b
  |} in
  if not (contains ~needle:"_Static_assert(OCAMLCC_EMBEDDED_MAX_FIELDS >=" mut_out.source) then
    failwith "expected _Static_assert for OCAMLCC_EMBEDDED_MAX_FIELDS";
  (* Tagged external C calls (OCaml -> C) *)
  let ext_out = expect_success {|
    external board_read_matrix : unit -> int = "board_read_matrix"
    external usb_send_report : bytes -> unit = "usb_send_report"
    external bytes_create : int -> bytes = "caml_create_bytes"
    external bytes_set : bytes -> int -> char -> unit = "%bytes_safe_set"
    external char_of_int : int -> char = "%identity"
    let tick () =
      let m = board_read_matrix () in
      let b = bytes_create 4 in
      bytes_set b 0 (char_of_int m);
      usb_send_report b;
      m
  |} in
  if not (contains ~needle:"extern ocamlcc_embedded_value board_read_matrix(" ext_out.source) then
    failwith "expected extern declaration for board_read_matrix";
  if not (contains ~needle:"extern ocamlcc_embedded_value usb_send_report(" ext_out.source) then
    failwith "expected extern declaration for usb_send_report";
  (* Closures and higher-order calls: top-level fn values, capturing lambdas, PAP, over-app *)
  let clos_out = expect_success {|
    type pair = { a : int; b : int }
    external ( + ) : int -> int -> int = "%addint"
    let inc x = x + 1
    let add x y = x + y
    let apply_twice f x = f (f x)
    let make_adder k = fun x -> x + k
    let make_pair_adder p = fun x -> x + p.a + p.b
    let test_ho x =
      let r1 = apply_twice inc x in
      let add3 = add 3 in
      let r2 = add3 10 + add3 20 in
      let r3 = make_adder 10 5 in
      let f = make_pair_adder { a = 2; b = 3 } in
      let r4 = f 7 + f 8 in
      r1 + r2 + r3 + r4
  |} in
  if not (contains ~needle:"ocamlcc_embedded_apply" clos_out.source) then
    failwith "expected ocamlcc_embedded_apply in generated C";
  if not (contains ~needle:"ocamlcc_embedded_closure" clos_out.source) then
    failwith "expected ocamlcc_embedded_closure in generated C";
  (* Determinism: repeated compilation produces identical C and header *)
  let det1 = expect_success "external ( + ) : int -> int -> int = \"%addint\" let f x = x + 1" in
  let det2 = expect_success "external ( + ) : int -> int -> int = \"%addint\" let f x = x + 1" in
  if det1.source <> det2.source || det1.header <> det2.header then
    failwith "embedded C output is not deterministic"
