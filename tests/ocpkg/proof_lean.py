"""Optional integration test. Run with Lean 4 and Z3 installed."""
import hashlib
import os
from pathlib import Path
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
translator = Path(__file__).resolve().parents[2] / "tools" / "proof-to-lean.py"
with tempfile.TemporaryDirectory(prefix="ocpkg-lean-") as tmp:
    root = Path(tmp)

    def run(*args, fails=False):
        proc = subprocess.run(args, cwd=root, text=True, capture_output=True,
                              env=dict(os.environ, OCPKG_CACHE=str(root / "cache")),
                              timeout=90)
        assert (proc.returncode != 0) == fails, (args, proc.stdout, proc.stderr)
        return proc.stdout + proc.stderr if fails else proc.stdout

    def check(script, fails=False):
        source = run(sys.executable, translator, script)
        digest = hashlib.sha256(script.read_bytes()).hexdigest()
        assert digest in source
        lean = root / "Replay.lean"
        lean.write_text(source + f"#print axioms replay_{digest[:16]}\n")
        output = run(os.environ.get("OCC_LEAN", "lean"), "-j1", "-DwarningAsError=true",
                     lean, fails=fails)
        if fails:
            assert "counterexample" in output, output
        else:
            assert "sorry" not in output, output
            print(output.strip())

    run(tool, "init", "replay")
    (root / "src" / "math.mli").write_text("""val cancel : int -> int -> int
(*@ r = cancel x y ensures r = x *)
""")
    impl = root / "src" / "math.ml"
    impl.write_text("let cancel x y = (x + y) - y\n")
    run(tool, "prove", "--export", "good")
    check(next((root / "good").glob("*ensures*.smt2")))
    impl.write_text("let cancel x y = (x + y) + y\n")
    run(tool, "prove", "--export", "bad", fails=True)
    check(next((root / "bad").glob("*ensures*.smt2")), fails=True)

    (root / "src" / "math.mli").write_text("""val advance : int -> int -> int
(*@ r = advance x y requires x < y ensures r = x + 1 *)
""")
    impl.write_text("let advance x y = if x < y then x + 1 else x\n")
    run(tool, "prove", "--target", "embedded", "--export", "guarded")
    guarded = root / "guarded"
    check(next(guarded.glob("*overflow*.smt2")))
    check(next(guarded.glob("*ensures*.smt2")))
    feasibility = next(guarded.glob("*requires*.smt2"))
    assert "feasibility" in run(sys.executable, translator, feasibility, fails=True)

    # Replay the caller's use of a checked postcondition as well as the
    # separate precondition and helper obligations, including warm exports.
    (root / "src" / "math.mli").write_text("""val ident : int -> int
(*@ r = ident x requires x >= 0 ensures r = x *)
val keep : int -> int
(*@ r = keep x ensures r = x *)
""")
    impl.write_text("let ident x = x\nlet keep x = if x < 0 then x else ident x\n")
    run(tool, "prove", "Math.keep", "--target", "embedded")
    run(tool, "prove", "Math.keep", "--target", "embedded", "--export", "calls")
    calls = root / "calls"
    for pattern in ["Math_keep_call_requires*.smt2", "Math_ident_ensures*.smt2",
                    "Math_keep_ensures*.smt2"]:
        script, = calls.glob(pattern)
        check(script)

    (root / "src" / "math.mli").write_text("""val first : int array -> int
(*@ r = first a ensures Array.length a = 0 -> r = 0 *)
""")
    impl.write_text("let first (a : int array) = if Array.length a > 0 then a.(0) else 0\n")
    run(tool, "prove", "--export", "arrays")
    check(next((root / "arrays").glob("*bounds*.smt2")))
    check(next((root / "arrays").glob("*ensures*.smt2")))

    # SMT signed division has a defined zero-divisor result, even though the
    # OCaml verifier generates a separate check excluding zero on valid paths.
    division = root / "division.smt2"
    division.write_text("""(set-logic QF_BV)
(declare-const v0 (_ BitVec 4))
(assert (not (and (= (bvsdiv v0 (_ bv0 4))
                     (ite (bvslt v0 (_ bv0 4)) (_ bv1 4) (_ bv15 4)))
                  (and (= (bvsrem v0 (_ bv0 4)) v0)
                       (= (bvsdiv (_ bv8 4) (bvneg (_ bv1 4))) (_ bv8 4))))))
(check-sat)
""")
    paths = dict(line.split("=", 1) for line in run(tool, "env").splitlines())
    assert run(paths["OCC_Z3"], "-smt2", division).strip() == "unsat"
    check(division)

    # Refuse unrecognized constraints and additional queries.
    invalid = root / "invalid.smt2"
    for command in ["(assert (unmodeled v0))", "(check-sat)", "(declare-const v0 Bool)"]:
        invalid.write_text(division.read_text().replace("(check-sat)", command + "\n(check-sat)"))
        run(sys.executable, translator, invalid, fails=True)
