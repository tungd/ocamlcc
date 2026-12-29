open Proof_solver

let require = function Ok x -> x | Error msg -> failwith msg
let safe = {|
(set-logic QF_BV)
(declare-const v0 (_ BitVec 31))
(assert (not (= (bvadd v0 (_ bv0 31)) v0)))
|}

let () =
  let initial = Sys.getenv_opt "OCC_Z3" in
  let cache = Filename.temp_dir "solver-cache-" "" in
  at_exit (fun () -> Sys_util.rm_rf cache);
  Unix.putenv "OCC_CACHE" cache;
  Sys_util.with_temp_dir "mock solver-" (fun root ->
    let exe = Filename.concat root "z3" in
    Unix.putenv "OCC_Z3" exe;
    let run ?(timeout_ms=4000) command =
      Sys_util.write_file exe ("#!/bin/sh\n" ^ command ^ "\n");
      Unix.chmod exe 0o700;
      let solver = require (create ~root ~timeout_ms ~export:None) in
      solve solver ~name:"Range.safe" ~inputs:[] ~smt:safe
    in
    assert (require (run "echo unsat") = (Proved,false));
    (* Fingerprinting both binaries should reuse the package digest index.
       Replacing the solver must still invalidate the successful receipt. *)
    assert (Sys.file_exists (Filename.concat cache "stat-index"));
    (* Older Z3 versions may not recognize the search option. A rejected
       option can be removed before submitting the unchanged obligation. *)
    assert (require (run {|
case "$*" in
  *rewriter.bv_sort_ac*) echo "ERROR: unknown parameter 'rewriter.bv_sort_ac'"; exit 110 ;;
  *) echo unsat ;;
esac|}) = (Proved,false));
    assert (require (run "echo unknown") = (Unknown "solver returned unknown",false));
    assert (require (run "echo unknown") = (Unknown "solver returned unknown",false));
    assert (Result.is_error (run "echo unsat; exit 7"));
    assert (Result.is_error (run "echo unsat; echo malformed"));
    assert (require (run ~timeout_ms:50 "echo unsat; exec sleep 5") = (Unknown "solver timeout",false)));
  Sys_util.with_temp_dir "mock-proof-reuse-" (fun cache ->
    Sys_util.with_temp_dir "worktrees-" (fun root ->
      let exe = Filename.concat root "z3" in
      Sys_util.write_file exe "#!/bin/sh\necho unsat\n";
      Unix.chmod exe 0o700;
      Unix.putenv "OCC_CACHE" cache;
      Unix.putenv "OCC_Z3" exe;
      let wt1 = Filename.concat root "wt1" in
      let wt2 = Filename.concat root "wt2" in
      Sys_util.mkdir_p wt1;
      Sys_util.mkdir_p wt2;
      let s1 = require (create ~root:wt1 ~timeout_ms:4000 ~export:None) in
      let s2 = require (create ~root:wt2 ~timeout_ms:4000 ~export:None) in
      assert (require (solve s1 ~name:"Range.safe" ~inputs:[] ~smt:safe) = (Proved, false));
      assert (require (solve s2 ~name:"Range.safe" ~inputs:[] ~smt:safe) = (Proved, true));
      assert (require (solve s2 ~name:"Range.safe" ~inputs:[] ~smt:("; altered\n" ^ safe)) = (Proved, false));
      assert (Sys.file_exists (Filename.concat wt1 ".ocpkg/cache/proof/manifest.txt"));
      assert (Sys.file_exists (Filename.concat wt2 ".ocpkg/cache/proof/manifest.txt"))));
  (match initial, Sys_util.find_in_path "z3" with
  | Some z3, _ | None, Some z3 -> Unix.putenv "OCC_Z3" z3
  | None, None -> print_endline "Skipping real Z3 examples (set OCC_Z3)"; exit 0)

let () =
  Sys_util.with_temp_dir "proof-cache-isolated-" (fun cache ->
    Unix.putenv "OCC_CACHE" cache;
    Sys_util.with_temp_dir "proof solver-" (fun root ->
      let solver = require (create ~root ~timeout_ms:4000 ~export:None) in
      let solve = solve solver ~name:"Range.safe" ~inputs:["x","v0"] in
      assert (require (solve ~smt:safe) = (Proved, false))))

let unsafe = {|
(set-logic QF_AUFBV)
(declare-const v0 (_ BitVec 31))
(declare-const v1 (_ BitVec 63))
(declare-const v2 Bool)
(declare-const v3 (Array (_ BitVec 31) (_ BitVec 31)))
(assert (and (= v0 (_ bv1073741824 31)) (= v1 (_ bv9223372036854775807 63))
             (not v2) (= v0 (select v3 (_ bv0 31)))))
|}

let () =
  Sys_util.with_temp_dir "solver-" (fun root ->
    let solver = require (create ~root ~timeout_ms:4000 ~export:None) in
    let inputs = ["i","v0"; "n","v1"; "flag","v2"] in
    let result = require (solve solver ~name:"Range.edge" ~inputs ~smt:unsafe) in
    assert (result = (Counterexample ["i","-1073741824";"n","-1";"flag","false"], false)))

let () =
  Sys_util.with_temp_dir "solver-cache-" (fun root ->
    Unix.putenv "OCC_CACHE" (Filename.concat root "cache");
    let solver = require (create ~root ~timeout_ms:4000 ~export:None) in
    let feasible smt = require (solve ~feasibility:true solver
        ~name:"Range.safe" ~inputs:["x","v0"] ~smt) in
    let solve smt = require (solve solver ~name:"Range.safe" ~inputs:["x","v0"] ~smt) in
    assert (solve safe = (Proved,false));
    assert (solve safe = (Proved,true));
    assert (feasible safe = (Inconsistent,false));
    assert (feasible safe = (Inconsistent,false));
    assert (feasible unsafe = (Proved,false));
    assert (feasible unsafe = (Proved,true));
    assert (solve ("; changed assumption\n" ^ safe) = (Proved,false));
    assert (solve unsafe = (Counterexample ["x","-1073741824"],false));
    assert (solve unsafe = (Counterexample ["x","-1073741824"],false)))

let () =
  Sys_util.with_temp_dir "proof export-" (fun root ->
    Unix.putenv "OCC_CACHE" (Filename.concat root "cache");
    let dir = Filename.concat root "replay" in
    let solver = require (create ~root ~timeout_ms:4000 ~export:(Some dir)) in
    let name = "../../Range.safe" in
    let prove () = require (solve solver ~name ~inputs:["x","v0"] ~smt:safe) in
    assert (prove () = (Proved,false));
    let file = match Sys_util.files_with_extensions dir [".smt2"] with
      | [file] -> file | _ -> failwith "missing SMT replay"
    in
    let script = Sys_util.read_file file in
    assert (List.mem "; v0 = x" (String.split_on_char '\n' script));
    Sys.remove file;
    assert (prove () = (Proved,true));
    assert (Sys_util.read_file file = script);
    let z3 = Option.value ~default:"z3" (Sys.getenv_opt "OCC_Z3") in
    assert (require (Sys_util.capture_cmd z3 ["-smt2";file]) = "unsat"))

let () =
  Sys_util.with_temp_dir "interactive-" (fun root ->
    let solver = require (create ~root ~timeout_ms:4000 ~export:(Some root)) in
    ignore (require (solve solver ~name:"Range.edge" ~inputs:["i","v0"] ~smt:unsafe));
    let file = List.hd (Sys_util.files_with_extensions root [".smt2"]) in
    let z3 = Sys.getenv "OCC_Z3" in
    let session = Filename.concat root "session.smt2" in
    Sys_util.write_file session (Sys_util.read_file file ^ {|
(push 1)
(assert (bvsge v0 (_ bv0 31)))
(check-sat)
(pop 1)
(check-sat)
|});
    assert (require (Sys_util.capture_cmd z3 ["-smt2";session]) = "sat\nunsat\nsat"))
