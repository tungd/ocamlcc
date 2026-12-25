let source = {|
  external observe : 'a -> unit = "probe_observe"
  external compare : 'a -> 'a -> int = "caml_compare"
  let order a b = compare a b
  let duplicate v = v, v
  let discard v = observe v
|}

let () =
  let il =
    match Pipeline.compile_source
      { (Pipeline.Request.create ~filename:"arc_inline.ml" ~modname:"Arc_inline") with
        nopervasives = true; nostdlib = true } source with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let require fragment =
    let pattern = Str.regexp_string fragment in
    try ignore (Str.search_forward pattern il 0)
    with Not_found -> failwith ("missing in generated QBE: " ^ fragment)
  in
  List.iter require
    ["call extern $arc_mutator_enter("; "call extern $arc_alloc_pair("; "atincw "; "atdecw ";
     "call extern $ocamlcc_release_dead("; "call extern $arc_release(";
     " =l and "; " =l cultl "; "call extern $caml_compare("; "%isint."; "%cdiff."]

let () =
  let il =
    match Pipeline.compile_source
      { (Pipeline.Request.create ~filename:"arc_fields.ml" ~modname:"Arc_fields") with
        nopervasives = true; nostdlib = true } {|
      external get : 'a array -> int -> 'a = "%array_safe_get"
      external set : 'a array -> int -> 'a -> unit = "%array_safe_set"
      external observe : 'a -> unit = "probe_observe"
      external choose : string -> bool = "probe_choose"
      type t = { mutable count : int; mutable item : string option }
      type immutable = { key : string; count : int }
      let inspect r =
        let key = r.key in observe r; observe key; observe r
      let rebuild r flag =
        let key = r.key in
        observe r;
        if flag then r else { key; count = 0 }
      let snapshot r =
        let item = r.item in observe r; observe item; observe r
      type tree = Leaf | Node of tree * string * tree
      let rec select = function
        | Leaf -> Leaf
        | Node (left, key, right) -> if choose key then select left else select right
      let int_store (r : t) count = r.count <- count
      let no_item r = r.item <- None
      let item r = r.item
      let get_pointer (a : string option array) i = get a i
      let set_pointer (a : string option array) i value = set a i value
      let set_int (a : int array) i value = set a i value
    |} with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let check name instruction expected =
    let find text start =
      Str.search_forward (Str.regexp_string text) il start
    in
    let start = find ("function l $ocamlcc_Arc_fields." ^ name ^ "(") 0 in
    let stop = find "\n}" start in
    let present =
      match find instruction start with
      | index -> index < stop
      | exception Not_found -> false
    in
    if present <> expected then
      failwith (Printf.sprintf "%s: expected %S = %b" name instruction expected)
  in
  check "int_store" "%oldf" false;
  check "int_store" "storel " true;
  check "no_item" "%oldf" true;
  check "inspect" "atincw " false;
  check "snapshot" "atincw " true;
  check "rebuild" "atincw " true;
  let find text pos = Str.search_forward (Str.regexp_string text) il pos in
  let rebuild = find "function l $ocamlcc_Arc_fields.rebuild(" 0 in
  if find "atincw " rebuild < find "call extern $probe_observe(" rebuild then
    failwith "retain the projected key only in the branch that takes ownership";
  let select = find "function l $ocamlcc_Arc_fields.select(" 0 in
  let first_retain = find "atincw " select in
  if first_retain < find "call extern $probe_choose(" select || first_retain > find "\n}" select then
    failwith "retain only the selected child before releasing the tree";
  List.iter (fun name -> check name "arc_release_val" false)
    ["int_store"; "no_item"];
  List.iter (fun name -> check name "call extern $arc_release_val(" true)
    ["set_pointer"; "set_int"];
  List.iter (fun name ->
    check name "arc_retain_val" false;
    check name "atincw " true)
    ["item"; "get_pointer"]

let () =
  let source = {|
    external observe : 'a -> unit = "probe_observe"
    external create : int -> bytes = "caml_create_bytes"
    external make : int -> int -> int array = "caml_array_make"
    external get : int array -> int -> int = "%array_safe_get"
    external to_float : int -> float = "%floatofint"
    external (+) : int -> int -> int = "%addint"
    type 'a choice = Empty | Filled of 'a

    let unknown v = observe v
    let fresh (v : int) = let live = (v, v) in observe live
    let duplicate_fresh (v : int) = let live = (v, v) in observe (live, live)
    let phi cond (a : int) (b : int) =
      let live = if cond then (a, a) else (b, b) in observe live
    let mixed cond v =
      let live = if cond then Filled v else Empty in observe live
    let allocated_bytes size = observe (create size)
    let allocated_array size = observe (make size 1)
    let boxed n = observe (to_float n)
    let captured n = let f x = x + n in observe f
    let dereferenced a i = let x = get a i in observe x; observe a
    let conditional flag a =
      (if flag then observe (get a 0) else ()); observe a
    let loop a n = for i = 0 to n do observe (get a i) done
  |} in
  let il =
    match Pipeline.compile_source
      { (Pipeline.Request.create ~filename:"heap_guards.ml" ~modname:"Heap_guards") with
        nopervasives = true; nostdlib = true } source with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let body name =
    let find text pos = Str.search_forward (Str.regexp_string text) il pos in
    let start = find ("function l $ocamlcc_Heap_guards." ^ name ^ "(") 0 in
    String.sub il start (find "\n}" start - start)
  in
  let contains text fragment =
    try ignore (Str.search_forward (Str.regexp_string fragment) text 0); true
    with Not_found -> false
  in
  List.iter (fun name ->
    if contains (body name) "@rc_check." then failwith (name ^ ": split tag and null guard");
    if not (contains (body name) " =l cultl 1, %rc_lowbit.") then
      failwith (name ^ ": missing nullable heap guard"))
    ["unknown"; "mixed"; "conditional"];
  let dereferenced = body "dereferenced" in
  let receiver_pattern = Str.regexp "=l sub \\(%[^ ,]+\\), 8" in
  let _ = Str.search_forward receiver_pattern dereferenced 0 in
  let receiver = Str.matched_group 1 dereferenced in
  let success = Str.search_forward (Str.regexp_string "\n@bnd_ok.") dereferenced 0 in
  let success = String.sub dereferenced success (String.length dereferenced - success) in
  if not (contains success ("call extern $arc_release(l " ^ receiver ^ ")")) then
    failwith "dereferenced: missing receiver release";
  if contains success ("=l neg " ^ receiver ^ "\n") then
    failwith "dereferenced: guarded receiver after bounds check";
  let loop = body "loop" in
  if not (contains loop "cultl %fori.") then
    failwith "loop: bounds check did not use raw induction variable";
  List.iter (fun (name, prefix) ->
    let text = body name in
    if not (contains text ("call extern $arc_release(l %" ^ prefix)) then
      failwith (name ^ ": missing release of allocated value");
    if contains text "%rc_lowbit." then
      failwith (name ^ ": redundant heap guard"))
    [ "fresh", "blk."; "phi", "if."; "allocated_bytes", "bytes.";
      "allocated_array", "arr."; "boxed", "fbox."; "captured", "clos." ];
  let duplicate = body "duplicate_fresh" in
  if not (contains duplicate "atincw %rc_header.") then
    failwith "duplicate_fresh: missing inline atomic retain of allocated value";
  if contains duplicate "%rc_lowbit." then failwith "duplicate_fresh: redundant heap guard"

let () =
  let source = {|
    external risky : int -> int = "probe_risky"
    external ( + ) : int -> int -> int = "%addint"
    let use n = risky n + 1
  |} in
  let body =
    let il =
      match Pipeline.compile_source
        { (Pipeline.Request.create ~filename:"exn_fast.ml" ~modname:"Exn_fast") with
          nopervasives = true; nostdlib = true } source with
      | Ok { Pipeline.Output.ssa = il; _ } -> il
      | Error error -> failwith error
    in
    let find text pos = Str.search_forward (Str.regexp_string text) il pos in
    let start = find "function l $ocamlcc_Exn_fast.use(" 0 in
    String.sub il start (find "\n}" start - start)
  in
  let contains text pattern =
    match Str.search_forward (Str.regexp_string pattern) text 0 with
    | _ -> true
    | exception Not_found -> false
  in
  if not (contains body "loadw extern $ocamlcc_exn_active") then
    failwith "exception check has no process-wide fast path";
  if not (contains body "call extern $ocamlcc_get_exn(") then
    failwith "exception check lost its slow path"

let () =
  let source = {|
    external risky : int -> int = "probe_risky"
    external keep : string -> int = "probe_keep" [@@noalloc]
    external raise : exn -> 'a = "%raise"
    external ( + ) : int -> int -> int = "%addint"
    let call text n = let result = risky n in result + keep text
    let branch text e cond = if cond then raise e else keep text
  |} in
  let il =
    match Pipeline.compile_source
      { (Pipeline.Request.create ~filename:"arc_cold.ml" ~modname:"Arc_cold") with
        nopervasives = true; nostdlib = true } source with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let find text pos = Str.search_forward (Str.regexp_string text) il pos in
  let contains text pattern =
    match Str.search_forward (Str.regexp_string pattern) text 0 with
    | _ -> true
    | exception Not_found -> false
  in
  let check fn first next =
    let start = find ("function l $ocamlcc_Arc_cold." ^ fn ^ "(") 0 in
    let error = find ("\n@" ^ first ^ ".") start in
    let success = find ("\n@" ^ next ^ ".") error in
    let cleanup = String.sub il error (success - error) in
    if not (contains cleanup "call extern $arc_release_val(") then
      failwith (fn ^ ": missing compact release in exception cleanup");
    if contains cleanup "%rc_count." then
      failwith (fn ^ ": inlined reference counts in exception cleanup");
    let normal = String.sub il success (find "\n}" success - success) in
    if not (contains normal "%rc_count.") then
      failwith (fn ^ ": lost inline reference counts on the normal path")
  in
  check "call" "exn_err" "exn_ok";
  check "branch" "then" "else"

let () =
  let source = {|
    external length : string -> int = "%string_length"
    external first : 'a * 'b -> 'a = "%field0"
    let capture keep discarded =
      let pair = keep, discarded in
      fun () -> length (first pair)
  |} in
  let request = Pipeline.Request.create ~filename:"capture_fields.ml" ~modname:"Capture_fields" in
  let ssa = match Pipeline.compile_source { request with nostdlib = true; nopervasives = true } source with
    | Ok output -> output.ssa
    | Error error -> failwith error in
  let find text start = Str.search_forward (Str.regexp_string text) ssa start in
  let start = find "function l $ocamlcc_Capture_fields.capture(" 0 in
  let finish = find "\n}" start in
  let allocate start = find "call extern $arc_alloc" start in
  let closure = allocate start in
  if closure >= finish then failwith "expected one closure allocation";
  match allocate (closure + 1) with
  | pos when pos < finish -> failwith "closure captures a wrapper around its only field"
  | _ | exception Not_found -> ()

let () =
  let source = {|
    external consume : 'a -> 'b -> unit = "probe_consume"
    let unpack (a, b) = consume a b
    let swap (a, b) = b, a
    let rotate (a, b, c, d, _) = d, a, b, c
    type pair = { mutable left : string; right : string }
    let snapshot p = consume p.left p.right
    let second (_, b) = b
    let first (a, _) = a
    let keep p = let a, b = p in consume a b; p
  |} in
  let il =
    match Pipeline.compile_source
      { (Pipeline.Request.create ~filename:"arc_take.ml" ~modname:"Arc_take") with
        nopervasives = true; nostdlib = true } source with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error error -> failwith error
  in
  let find sub = Str.search_forward (Str.regexp_string sub) il in
  let check name expected =
    let start = find ("function l $ocamlcc_Arc_take." ^ name ^ "(") 0 in
    let stop = find "\n}" start in
    let has text =
      match find text start with n -> n < stop | exception Not_found -> false
    in
    if has "call extern $arc_take_fields(" <> expected || (expected && has "atincw ") then
      failwith ("wrong pair ownership transfer for " ^ name)
  in
  List.iter (fun name -> check name true) ["swap"; "unpack"; "rotate"; "first"];
  List.iter (fun name -> check name false) ["snapshot"; "second"; "keep"]
