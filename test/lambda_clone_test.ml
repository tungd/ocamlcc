let compile ?(mode = Build_mode.Release) source =
  let request =
    { (Pipeline.Request.create ~filename:"lambda_clone.ml" ~modname:"Lambda_clone") with mode }
  in
  match Pipeline.compile_source request source with
  | Ok { Pipeline.Output.ssa; _ } -> ssa
  | Error error -> failwith error

let contains text fragment =
  match Str.search_forward (Str.regexp_string fragment) text 0 with
  | _ -> true
  | exception Not_found -> false

let function_body il name =
  let start = Str.search_forward
    (Str.regexp_string ("function l $ocamlcc_Lambda_clone." ^ name ^ "(")) il 0 in
  let stop = Str.search_forward (Str.regexp_string "\n}") il start in
  String.sub il start (stop - start)

let () =
  let source = {|
    external observe : int -> unit = "probe_observe"
    let run base n =
      let step i = observe (base + i) in
      let rec iterate f i =
        if i > 0 then (f i; iterate f (i - 1))
      in
      iterate step n
  |} in
  let release = compile source in
  let run = function_body release "run" in
  assert (contains release "$probe_observe(");
  if contains release "call extern $ocamlcc_apply" then
    failwith "the recursive iterator still calls the known callback indirectly";
  if contains run "call extern $arc_alloc(" then
    failwith "calling the specialized iterator still allocates a closure";
  let debug = compile ~mode:Debug source in
  assert (contains debug "call extern $ocamlcc_apply")

let () =
  let il = compile {|
    external observe : int -> unit = "probe_observe"
    let run n =
      let step x = observe (x + n) in
      let rec even f i =
        if i = 0 then f i else odd (i - 1) f
      and odd i f =
        if i = 0 then f i else even f (i - 1)
      in
      even step n;
      even step (n + 1)
  |} in
  if contains il "call extern $ocamlcc_apply" then
    failwith "the mutual recursion still calls its invariant callback indirectly";
  let count =
    Str.split_delim (Str.regexp_string "call extern $probe_observe(") il |> List.length
  in
  if count <> 3 then
    failwith "the two call sites should share one pair of specialized bodies"

let () =
  let il = compile {|
    let run_ref n =
      let total = ref 0 in
      let step i = total := !total + i in
      let rec iterate f i =
        if i > 0 then (f i; iterate f (i - 1))
      in
      iterate step n;
      !total
  |} in
  let run = function_body il "run_ref" in
  if not (contains run "alloc8 8") || contains run "call extern $arc_alloc(" then
    failwith "the reference accumulator should use a stack slot"

let () =
  let il = compile {|
    external observe : int -> unit = "probe_observe"
    let dynamic choose n =
      let step =
        if choose then (fun i -> observe (n + i))
        else (fun i -> observe (n - i))
      in
      let rec iterate f i =
        if i > 0 then (f i; iterate f (i - 1))
      in
      iterate step n
    let keep n =
      let step i = observe (n + i) in
      let rec iterate f i =
        if i > 0 then (f i; iterate f (i - 1))
      in
      (iterate [@inlined never]) step n
  |} in
  assert (contains (function_body il "dynamic") "call extern $arc_alloc(");
  assert (contains (function_body il "keep") "call extern $arc_alloc(")

(* A literal callback is as known as a named one. *)
let () =
  let il = compile {|
    let rec fold f acc = function [] -> acc | x :: rest -> fold f (f acc x) rest
    let sum base l = fold (fun a x -> a + x * base) 0 l
    let keep l = fold (Sys.opaque_identity (fun a x -> a + x)) 0 l
  |} in
  if contains (function_body il "sum") "$ocamlcc_apply"
     || contains (function_body il "sum") "$arc_alloc(" then
    failwith "a literal callback is still passed as a closure";
  let indirect = Str.split_delim (Str.regexp_string "call extern $ocamlcc_apply2_raw(") il in
  if List.length indirect <> 2 then
    failwith "only the original recursive function should call indirectly"

(* The entry forwards its callback to a function that does not call it back. *)
let () =
  let il = compile {|
    external observe : int -> unit = "probe_observe"
    let run n l =
      let rec first f i = function
        | [] -> second f i
        | _ :: l when i > 3 -> f i; first f (i + 1) l
        | _ :: l -> first f (i + 1) l
      and second f i = if i > 0 then (f i; second f (i - 1)) in
      first (fun x -> observe (x + n)) 0 l
  |} in
  if contains il "call extern $ocamlcc_apply" then
    failwith "a callback is still called indirectly after it is forwarded"
