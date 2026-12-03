let () =
  let request = Pipeline.Request.create ~filename:"sccp_join.ml" ~modname:"Sccp_join" in
  let source = {|
    external observe : int -> unit = "probe_observe"
    external unreachable : unit -> int = "probe_unreachable"
    let joined choice =
      let truth = if choice then (observe 1; true) else (observe 2; true) in
      if truth then 42 else unreachable ()
    let varying count =
      let running = ref false in
      for i = 1 to count do running := i land 1 = 0 done;
      if !running then 42 else unreachable ()
  |} in
  let compile request =
    match Pipeline.compile_source request source with
    | Ok { Pipeline.Output.ssa; _ } -> ssa
    | Error error -> failwith error
  in
  let function_body il name =
    let search literal pos = Str.search_forward (Str.regexp_string literal) il pos in
    let start = search ("function l $ocamlcc_Sccp_join." ^ name ^ "(") 0 in
    let finish = search "\n}" start in
    String.sub il start (finish - start)
  in
  let calls name body =
    List.length (Str.split_delim (Str.regexp_string ("call extern $" ^ name)) body) - 1
  in
  let optimized = compile request in
  let joined = function_body optimized "joined" in
  assert (calls "probe_observe" joined = 2);
  assert (calls "probe_unreachable" joined = 0);
  assert (calls "probe_unreachable" (function_body optimized "varying") = 1);
  let debug = function_body (compile {request with mode = Build_mode.Debug}) "joined" in
  assert (calls "probe_unreachable" debug = 1)

let () =
  let open Anf_ir in
  let dead = Ident.create_local "dead" in
  let arg = Ident.create_local "arg" in
  let locs = Ident.Map.singleton dead (18, 3) in
  let impossible = Let (dead, Ccall ("probe_observe", []), StaticRaise (1, [Int 0])) in
  let body = If (Int 1, StaticRaise (1, [Int 1]), impossible) in
  let handler = Switch (Var arg,
      { result_rep = None; consts = [0, impossible; 1, Halt (Int 42)];
        blocks = []; fail = None }) in
  let code = StaticCatch (body, 1, [arg], handler, None) in
  let optimized =
    Anf_sccp.run { module_ident = Ident.create_persistent "Sccp_program";
      code; locs; value_kinds = Ident.Map.empty; inline_bodies = Ident.Map.empty;
      inline_initializers = [] }
  in
  assert (optimized.locs = locs);
  let rec contains_effect = function
    | Let (_, Ccall _, _) -> true
    | expr -> exists_child contains_effect expr
  in
  assert (not (contains_effect optimized.code))
