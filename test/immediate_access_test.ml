let check ?(owner_releases = Some 1) ?(transfers = 0) ~retains name source =
  let il =
    match
      Pipeline.compile_source
        { (Pipeline.Request.create ~filename:(name ^ ".ml") ~modname:(String.capitalize_ascii name)) with
          nopervasives = true; nostdlib = true } source
    with
    | Ok { Pipeline.Output.ssa = il; _ } -> il
    | Error message -> failwith message
  in
  let count_fragment text =
    let call = Str.regexp_string text in
    let rec count from acc =
      match Str.search_forward call il from with
      | index -> count (index + 1) (acc + 1)
      | exception Not_found -> acc
    in
    count 0 0
  in
  let count_calls name = count_fragment ("call extern $" ^ name ^ "(") in
  let actual =
    count_calls "arc_retain_val" + count_calls "arc_retain" + count_fragment "atincw "
  in
  if actual <> retains then
    failwith (Printf.sprintf "%s: expected %d retains, got %d" name retains actual);
  let taken = count_calls "arc_take_fields" in
  if taken <> transfers then
    failwith (Printf.sprintf "%s: expected %d field transfers, got %d" name transfers taken);
  if retains = 0 && transfers = 0 then
    Option.iter (fun expected ->
      (* A loan holds a reference only while other threads exist. *)
      let loans = count_fragment "call extern $arc_release_val(l %loan_ref." in
      let actual = count_calls "arc_release_val" + count_calls "arc_release" - loans in
      if actual <> expected then
        failwith (Printf.sprintf "%s: expected only the owner's releases, got %d" name actual))
      owner_releases

let () =
  check ~retains:0 "int_field"
    {|type t = { mutable v : int }
      external ( = ) : int -> int -> bool = "%equal"
      let f r = if r.v = 0 then 1 else 2|};
  check ~retains:0 "int_array"
    {|external get : 'a array -> int -> 'a = "%array_unsafe_get"
      external ( = ) : int -> int -> bool = "%equal"
      let f (a : int array) i = if get a i = 0 then 1 else 2|};
  check ~retains:0 "local_immutable_field"
    {|type t = { v : string }
      external length : string -> int = "%string_length"
      let f r = length r.v|};
  check ~retains:0 "local_mutable_field"
    {|type t = { mutable v : string }
      external length : string -> int = "%string_length"
      let f r = length r.v|};
  check ~transfers:1 ~retains:0 "field_passed_to_c"
    {|type t = { v : string }
      external use : string -> int = "foreign_use"
      let f r = use r.v|};
  check ~transfers:1 ~retains:0 "field_live_across_callback"
    {|type t = { v : string }
      external length : string -> int = "%string_length"
      let f r callback = let value = r.v in callback (); length value|};
  check ~retains:1 "mutable_field_live_across_callback"
    {|type t = { mutable v : string }
      external length : string -> int = "%string_length"
      let f r callback = let value = r.v in callback (); length value|};
  check ~retains:0 "nested_immutable_fields"
    {|type inner = { data : string }
      type outer = { inner : inner }
      external length : string -> int = "%string_length"
      let f r = let item = r.inner in length item.data|};
  check ~owner_releases:(Some 2) ~retains:0 "field_used_for_dispatch"
    {|type choice = Empty | Filled of string
      type t = { choice : choice }
      let f r = match r.choice with Empty -> 1 | Filled _ -> 2|};
  check ~retains:0 "array_store_via_field"
    {|type t = { data : int array }
      external set : 'a array -> int -> 'a -> unit = "%array_unsafe_set"
      let f r i v = set r.data i v|};
  check ~retains:0 "array_read_and_store_via_field"
    {|type t = { data : int array }
      external get : 'a array -> int -> 'a = "%array_unsafe_get"
      external set : 'a array -> int -> 'a -> unit = "%array_unsafe_set"
      external ( + ) : int -> int -> int = "%addint"
      let f r i =
        let data = r.data in
        let previous = get data i in
        set data i (previous + 1);
        previous|};
  check ~transfers:1 ~retains:0 "array_store_transfers_field"
    {|type t = { data : int array }
      external set : 'a array -> int -> 'a -> unit = "%array_unsafe_set"
      let f r destination = set destination 0 r.data|};
  check ~retains:0 "array_store_via_mutable_field"
    {|type t = { mutable data : int array }
      external set : 'a array -> int -> 'a -> unit = "%array_unsafe_set"
      let f r i v = set r.data i v|};
  check ~transfers:1 ~retains:0 "pointer_field"
    {|type t = { v : string }
      let f r = r.v|};
  check ~retains:1 "pointer_array"
    {|external get : 'a array -> int -> 'a = "%array_unsafe_get"
      let f (a : string array) i = get a i|};
  check ~owner_releases:None ~retains:0 "field_reads_in_loops"
    {|type t = { data : int array; label : string }
      external length : string -> int = "%string_length"
      external get : 'a array -> int -> 'a = "%array_unsafe_get"
      external set : 'a array -> int -> 'a -> unit = "%array_unsafe_set"
      external ( < ) : int -> int -> bool = "%lessthan"
      external ( + ) : int -> int -> int = "%addint"
      let f r high =
        let data = r.data in
        let label = r.label in
        for i = 0 to high do
          set data i (get data i + length label)
        done;
        while get data 0 < high do set data 0 (get data 0 + 1) done|}

let () =
  let source = {|
    type rect = { top : int; bottom : int; left : int; right : int }
    type mutable_rect = { mutable top : int; bottom : int; left : int; right : int }
    let rect top bottom left right : rect = { top; bottom; left; right }
    let mutable_rect top bottom left right : mutable_rect = { top; bottom; left; right }
  |} in
  match Pipeline.compile_source
    { (Pipeline.Request.create ~filename:"immediate_blocks.ml" ~modname:"Immediate_blocks") with
      nopervasives = true; nostdlib = true } source with
  | Error message -> failwith message
  | Ok { Pipeline.Output.ssa = il; _ } ->
      let require call =
        if not (try ignore (Str.search_forward (Str.regexp_string call) il 0); true
          with Not_found -> false)
        then failwith ("missing block layout: " ^ call)
      in
      require "call extern $arc_alloc(l 0, l 0, l 32)";
      require "call extern $arc_alloc(l 0, l 4, l 32)"

let () =
  check ~owner_releases:None ~retains:0 "mutable_optional_read"
    {|type t = { mutable content : bytes option }
      external length : bytes -> int = "%bytes_length"
      let f row = match row.content with None -> 0 | Some bytes -> length bytes|};
  check ~owner_releases:None ~retains:1 "mutable_optional_read_after_callback"
    {|type t = { mutable content : bytes option }
      external length : bytes -> int = "%bytes_length"
      let f row callback =
        let saved = row.content in
        callback row;
        match saved with None -> 0 | Some bytes -> length bytes|}

let () =
  let source = {|
    type slot = { mutable bytes : bytes }
    external length : bytes -> int = "%bytes_length"
    external cast : 'a -> 'b = "%identity"
    external positive : int -> int -> bool = "%greaterthan"
    let use_slot init replacement switch =
      let slot = { bytes = init } in
      if switch then slot.bytes <- replacement;
      if positive (length slot.bytes) 0 then slot.bytes else replacement
    let overwrite init replacement switch =
      let slot = { bytes = init } in
      if positive (length slot.bytes) 0 then (
        if switch then slot.bytes <- cast 0;
        slot.bytes)
      else replacement
  |} in
  match Pipeline.compile_source
    { (Pipeline.Request.create ~filename:"heap_slots.ml" ~modname:"Heap_slots") with
      nopervasives = true; nostdlib = true } source with
  | Error message -> failwith message
  | Ok { Pipeline.Output.ssa = il; _ } ->
      let has_slot_guard fn =
        let start = Str.search_forward (Str.regexp_string ("$ocamlcc_Heap_slots." ^ fn ^ "(")) il 0 in
        let stop = Str.search_forward (Str.regexp_string "\n}") il start in
        match Str.search_forward (Str.regexp "neg %mut\\.") il start with
        | index -> index < stop
        | exception Not_found -> false
      in
      if has_slot_guard "use_slot" then failwith "dereferenced slot should keep its heap proof";
      if not (has_slot_guard "overwrite") then failwith "slot write must invalidate its heap proof"
