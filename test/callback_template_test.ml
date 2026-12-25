(* Higher-order functions specialized for a callback in another unit. *)

let contains text part =
  match Str.search_forward (Str.regexp_string part) text 0 with
  | _ -> true
  | exception Not_found -> false

let compile request source =
  match Pipeline.compile_source request source with
  | Ok output -> output
  | Error error -> failwith error

let provider_source = {|
  let offset = ref 0
  let rec rev_append a b = match a with [] -> b | x :: a -> rev_append a (x :: b)
  let rec iter f = function [] -> () | x :: l -> f x; iter f l
  let rec fold f acc = function [] -> acc | x :: l -> fold f (f acc x) l
  (* curried result, private recursion, call to an exported sibling *)
  let select p =
    let rec go acc = function
      | [] -> rev_append acc []
      | x :: l -> if p x then go (x :: acc) l else go acc l
    in go []
  (* private helper outside the entry *)
  let rec number i f = function [] -> () | x :: l -> f i x; number (i + 1) f l
  let iteri f l = number 0 f l
  let[@tail_mod_cons] rec map f = function [] -> [] | x :: l -> let y = f x in y :: map f l
  let[@tail_mod_cons] rec pick f i = function
    | [] -> []
    | x :: l -> (match f i x with None -> pick f (i + 1) l | Some y -> y :: pick f (i + 1) l)
  let[@tail_mod_cons] rec grow i last f =
    if i > last then [] else if i = last then [f i]
    else let a = f i in let b = f (i + 1) in a :: b :: grow (i + 2) last f
  let build n f = grow 0 (n - 1) f
  let each f a = for i = 0 to Array.length a - 1 do f (Array.unsafe_get a i) done
  let first p l =
    let rec go = function [] -> invalid_arg "Provider.first" | x :: l -> if p x then x else go l in
    go l
  let shifted f x = f (x + !offset)
  let rec stored f = function [] -> [] | _ :: l -> f :: stored f l
  let[@inline never] rec opaque f = function [] -> () | x :: l -> f x; opaque f l
|}

let () =
  let dir = Filename.temp_dir "ocamlcc-template-" "" in
  Fun.protect ~finally:(fun () -> Sys_util.rm_rf dir) (fun () ->
    let prefix = Filename.concat dir "provider" in
    let provider = compile
      { (Pipeline.Request.create ~filename:(prefix ^ ".ml") ~modname:"Provider") with
        output_prefix = Some prefix; emit_cmi = true; export_policy = Seal } provider_source in
    Sys_util.write_file (prefix ^ ".o") "object";
    Export_summary.write_unit ~prefix provider.exports;
    Export_summary.write_unit_object (prefix ^ ".opt");
    let consume ?(mode = Build_mode.Release) source =
      (compile { (Pipeline.Request.create ~filename:"consumer.ml" ~modname:"Consumer") with
                 mode; include_dirs = [dir];
                 summaries = Some (Export_summary.Loader.create ()) } source).ssa in
    let indirect ssa = contains ssa "$ocamlcc_apply" in
    let calls ssa name = contains ssa ("$ocamlcc_Provider." ^ name ^ "__") in
    let specialized name source =
      let ssa = consume ("external observe : int -> unit = \"probe_observe\"\n" ^ source) in
      if indirect ssa then failwith (name ^ ": the callback is still called indirectly");
      if calls ssa name then failwith (name ^ ": the generic entry is still called");
      (* The copy depends on this implementation, not only on its interface. *)
      if not (contains ssa "call extern $ocamlcc_init_Provider__") then
        failwith (name ^ ": the copied body is not tied to its provider");
      ssa in
    ignore (specialized "iter" "let run n l = Provider.iter (fun x -> observe (x + n)) l");
    ignore (specialized "fold" "let run l = Provider.fold (fun a x -> a + x) 0 l");
    ignore (specialized "fold" "let add a x = a + x let run l = Provider.fold add 0 l");
    let select = specialized "select" "let run l = Provider.select (fun x -> x land 1 = 0) l" in
    assert (calls select "rev_append");
    ignore (specialized "iteri" "let run l = Provider.iteri (fun i x -> observe (i * x)) l");
    ignore (specialized "map" "let run l = Provider.map (fun x -> x + 1) l");
    (* the rewrite of [pick] calls [f] twice *)
    ignore (specialized "pick"
      "let run l = Provider.pick (fun i x -> if x > i then Some (x * 2 + i) else None) 0 l");
    ignore (specialized "build" "let run n = Provider.build n (fun i -> i * 2)");
    ignore (specialized "each" "let run a = Provider.each (fun x -> observe x) a");
    ignore (specialized "first" "let run l = Provider.first (fun x -> x > 3) l");
    ignore (specialized "iter"
      "let run l = Provider.iter (fun r -> Provider.iter (fun x -> observe x) r) l");
    (* These keep the ordinary call. *)
    let generic name source =
      let ssa = consume source in
      if not (calls ssa name) then failwith (name ^ ": expected the generic entry") in
    generic "iter" "let run f l = Provider.iter f l";
    generic "stored" "let run l = Provider.stored (fun x -> x + 1) l";
    generic "shifted" "let run x = Provider.shifted (fun x -> x + 1) x";
    generic "opaque" "let run l = Provider.opaque (fun x -> ignore (x + 1)) l";
    generic "iter" "let run l = (Provider.iter [@inlined never]) (fun x -> ignore (x + 1)) l";
    assert (indirect provider.ssa);
    let debug = consume ~mode:Debug "let run l = Provider.iter (fun x -> ignore (x + 1)) l" in
    if not (calls debug "iter") then failwith "debug builds should not copy the body";
    (* A damaged body falls back to the call. *)
    let sidecar = prefix ^ ".exports" in
    let text = Sys_util.read_file sidecar in
    assert (contains text " template=");
    Sys_util.write_file sidecar (Str.global_replace (Str.regexp_string " template=") " template=bogus," text);
    generic "iter" "let run l = Provider.iter (fun x -> ignore (x + 1)) l")
