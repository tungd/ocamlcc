let ok = function Ok x -> x | Error e -> failwith e

let has_sub ~sub s =
  match Str.search_forward (Str.regexp_string sub) s 0 with
  | _ -> true
  | exception Not_found -> false

let lower_unit mli ml =
  Sys_util.with_temp_dir "proof-region" (fun dir ->
    let mli_path = Filename.concat dir "spec.mli" in
    let ml_path = Filename.concat dir "demo.ml" in
    Sys_util.write_file mli_path mli;
    Sys_util.write_file ml_path ml;
    let specs = ok (Contracts.parse ~filename:mli_path mli) in
    let impl_res =
      Frontend.with_implementation
        ~ast:(Frontend.parse_file Parse.implementation ~filename:ml_path ml_path)
        ~include_dirs:[dir] ~hidden_include_dirs:[]
        ~output_prefix:(Filename.concat dir "demo") ~emit_cmi:true
        ~nostdlib:false ~no_alias_deps:false ~open_modules:[]
        ~filename:ml_path ~modname:"Demo" ""
        (fun _ impl -> impl)
    in
    let impl = match impl_res with Ok x -> x | Error e -> failwith e.Frontend.msg in
    List.map (fun (spec : Contracts.t) ->
      Proof_lower.check_signature spec impl.signature;
      spec.name, (Proof_lower.lower 63 spec impl
        |> List.map (function Proof_ir.Check c -> c | Use _ -> failwith "unexpected call"))) specs)

let () =
  (* 1. Named region write with Array.disjoint + old() frame condition *)
  let res1 = lower_unit {|
    val write_dst : int array -> int array -> int -> unit
    (*@ r = write_dst dst src v
        writes {dst}
        requires Array.length dst > 0 && Array.length src > 0 && Array.disjoint dst src
        ensures Array.get dst 0 = v && Array.get src 0 = old (Array.get src 0) *)
  |} {|
    let write_dst (dst : int array) (_src : int array) (v : int) = dst.(0) <- v
  |} in
  let _, obs1 = List.hd res1 in
  let kinds1 = List.map (fun (o : Proof_ir.obligation) -> o.kind) obs1 in
  assert (List.mem "bounds" kinds1);
  assert (List.mem "alias write" kinds1);
  assert (List.mem "ensures" kinds1);
  assert (not (List.mem "region write" kinds1));
  let ensures_obs = List.filter (fun (o : Proof_ir.obligation) -> o.kind = "ensures") obs1 in
  assert (List.for_all (fun (o : Proof_ir.obligation) ->
    has_sub ~sub:"(set-logic QF_AUFBV)" o.smt && has_sub ~sub:"(store " o.smt) ensures_obs);
  let alias_ob = List.find (fun (o : Proof_ir.obligation) -> o.kind = "alias write") obs1 in
  assert (has_sub ~sub:"(distinct " alias_ob.smt);

  (* 2. Writing to non-writable array emits a direct `region write` failure obligation *)
  let res2 = lower_unit {|
    val write_wrong : int array -> int array -> unit
    (*@ r = write_wrong dst src writes {dst} requires Array.length src > 0 *)
  |} {|
    let write_wrong (_dst : int array) src = src.(0) <- 7
  |} in
  let _, obs2 = List.hd res2 in
  let reg_ob = List.find (fun (o : Proof_ir.obligation) -> o.kind = "region write") obs2 in
  assert (has_sub ~sub:"(not false)" reg_ob.smt);

  (* 3. Alias propagation without Array.disjoint models conditional aliasing *)
  let res3 = lower_unit {|
    val may_alias : int array -> int array -> unit
    (*@ r = may_alias a b
        requires Array.length a > 0 && Array.length b > 0
        ensures Array.get b 0 = old (Array.get b 0) *)
  |} {|
    let may_alias a (_b : int array) = a.(0) <- 42
  |} in
  let _, obs3 = List.hd res3 in
  let ens3 = List.find (fun (o : Proof_ir.obligation) -> o.kind = "ensures") obs3 in
  assert (has_sub ~sub:"(ite (and " ens3.smt && has_sub ~sub:"(= " ens3.smt);

  (* 4. Conditional write models path condition inside `ite` *)
  let res4 = lower_unit {|
    val cond_write : bool -> int array -> int -> unit
    (*@ r = cond_write c a v
        writes {a}
        requires Array.length a > 0 *)
  |} {|
    let cond_write c (a : int array) (v : int) = if c then a.(0) <- v
  |} in
  let _, obs4 = List.hd res4 in
  let bnd4 = List.find (fun (o : Proof_ir.obligation) -> o.kind = "bounds") obs4 in
  assert (has_sub ~sub:"(assert (and " bnd4.smt);

  (* 5. Mock solver validates region_id / distinct SMT terms acceptably *)
  Sys_util.with_temp_dir "mock-region-z3" (fun root ->
    let exe = Filename.concat root "z3" in
    Sys_util.write_file exe "#!/bin/sh\necho unsat\n";
    Unix.chmod exe 0o700;
    let prev = Sys.getenv_opt "OCC_Z3" in
    Unix.putenv "OCC_Z3" exe;
    Fun.protect ~finally:(fun () ->
      match prev with Some v -> Unix.putenv "OCC_Z3" v | None -> Unix.putenv "OCC_Z3" "")
      (fun () ->
        let solver = ok (Proof_solver.create ~root ~timeout_ms:4000 ~export:None) in
        List.iter (fun (o : Proof_ir.obligation) ->
          match ok (Proof_solver.solve solver ~name:o.kind ~inputs:o.inputs ~smt:o.smt) with
          | Proof_solver.Proved, _ -> ()
          | _ -> failwith "expected unsat") obs1));
  print_endline "proof_region_test: ok"
