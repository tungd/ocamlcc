"""Check direct calls to the worker's range helper through the public CLI."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
repo = Path(__file__).resolve().parents[2]
with tempfile.TemporaryDirectory(prefix="ocpkg-composition-") as tmp:
    root = Path(tmp)
    src = root / "src"
    src.mkdir()
    (root / "ocpkg.mod").write_text("module frames\nkind static\nsource src\n")

    def cli(*args, fails=False, **environment):
        result = subprocess.run(
            [tool, *args], cwd=root, text=True, capture_output=True, timeout=180,
            env=dict(os.environ, OCPKG_CACHE=str(root / "cache"), **environment),
        )
        assert result.returncode == int(fails), (args, result.stdout, result.stderr)
        return result.stdout

    def prove(symbol, target="native", **kwargs):
        result = cli("prove", symbol, "--target", target, "--json", **kwargs)
        checks = json.loads(result)["obligations"]
        assert {c["symbol"] for c in checks} == {symbol}, checks
        return checks

    for file in ["pkg_bounds.ml", "pkg_bounds.mli"]:
        shutil.copyfile(repo / "lib" / file, src / file)
    cli("tidy")
    frame = src / "frame.ml"
    interface = src / "frame.mli"
    interface.write_text("""val stop : int -> int -> int option
(*@ r = stop size avail
    requires 0 <= avail
    ensures Option.is_some r -> 4 <= Option.get r <= avail
    ensures Option.is_some r -> Option.get r - 4 = size *)
""")
    frame.write_text("let stop size avail = Pkg_bounds.advance 4 size avail\n")
    for target in ["native", "embedded"]:
        checks = prove("Frame.stop", target)
        assert all(c["status"] == "proved" for c in checks), checks
        assert sum(c["kind"] == "ensures" for c in checks) == 2, checks
        assert any(c["kind"] == "call requires" and c["via"] == ["Pkg_bounds.advance"]
                   for c in checks), checks

    # The caller must establish the precondition even when the callee is
    # already cached. The original source location is the application.
    interface.write_text(interface.read_text().replace("    requires 0 <= avail\n", ""))
    checks = prove("Frame.stop", fails=True)
    bad = next(c for c in checks if c["status"] == "counterexample")
    assert bad["kind"] == "call requires" and int(bad["inputs"]["avail"]) < 0, bad
    assert bad["location"]["start"] == {"line": 1, "column": 22}, bad
    assert all(c["status"] == "blocked" for c in checks if c["kind"] == "ensures"), checks
    diagnostics = json.loads(cli("check", "--verification", "error", "--json", fails=True))
    errors = [d for d in diagnostics["diagnostics"] if d.get("code") == "verification"]
    assert len(errors) == 1 and "Pkg_bounds.advance" in errors[0]["message"], errors

    # A call in a branch is only required there. An invalid callee blocks
    # reuse even with a cached selected caller and an unchanged signature.
    frame.write_text("""let stop size avail =
  if avail < 0 then None else Pkg_bounds.advance 4 size avail
""")
    prove("Frame.stop")
    assert all(c["cached"] for c in prove("Frame.stop"))
    helper = src / "pkg_bounds.ml"
    original = helper.read_text()
    helper.write_text(original.replace("used > limit - size", "used + size > limit"))
    failed = prove("Frame.stop", fails=True)
    assert any(c["kind"] == "call" and c["status"] == "blocked"
               and "Pkg_bounds.advance" in c["reason"] and "counterexample" in c["reason"]
               for c in failed), failed
    assert all(c["status"] == "blocked" for c in failed if c["kind"] == "ensures"), failed
    helper.write_text(original)
    prove("Frame.stop")

    # Same-unit and nested calls resolve to the exact declaration. Each
    # invocation has its own result, and a local name cannot borrow a proof.
    interface.write_text("""val ident : int -> int
(*@ r = ident x ensures r = x *)
val abs_diff : int -> int -> int
(*@ r = abs_diff x y requires 0 <= x <= y ensures r = y - x *)
val twice : int -> int -> int
(*@ r = twice x y requires 0 <= x <= y ensures r = y - x *)
""")
    good = """let ident x = x
let abs_diff x y = ident y - ident x
let twice x y = ident (abs_diff x y)
"""
    frame.write_text(good)
    assert all(c["status"] == "proved" for c in prove("Frame.twice"))
    frame.write_text(good.replace("ident y -", "let ident n = n + 1 in ident y -"))
    assert prove("Frame.abs_diff", fails=True)[0]["status"] == "unsupported"
    frame.write_text(good)
    missing = prove("Frame.twice", fails=True, OCC_Z3="no-such-ocamlcc-solver")
    assert any(c["status"] == "unknown" for c in missing), missing

    # A weaker, still true promise cannot give a caller the original result.
    prior = interface.read_text()
    interface.write_text(prior.replace("ident x ensures r = x", "ident x ensures r >= x"))
    weak = prove("Frame.abs_diff", fails=True)
    assert any(c["status"] == "counterexample" and c["kind"] == "ensures" for c in weak), weak
    interface.write_text(prior)
    prove("Frame.abs_diff")

    # The callee's old array means its state on entry to the call.
    readonly = """val get : int array -> int -> int
(*@ r = get a i writes {} requires 0 <= i < Array.length a
    ensures r = old (Array.get a i) *)
val overwrite : int array -> int
(*@ r = overwrite a writes {a} requires Array.length a > 0 ensures r = 7 *)
"""
    interface.write_text(readonly)
    frame.write_text("""let get a i = a.(i)
let overwrite a = a.(0) <- 7; get a 0
""")
    for target in ["native", "embedded"]:
        checks = prove("Frame.overwrite", target)
        assert all(c["status"] == "proved" for c in checks), checks
    interface.write_text(readonly.replace(" writes {}", ""))
    bad = prove("Frame.overwrite", fails=True)
    assert bad[0]["status"] == "unsupported" and "writes {}" in bad[0]["reason"], bad

    # A proof cannot depend on a particular order of evaluation of arguments.
    interface.write_text("""val second : int -> int -> int
(*@ r = second x y ensures r = y *)
val overwrite : int array -> int
(*@ r = overwrite a writes {a} requires Array.length a > 0 ensures r = 7 *)
""")
    frame.write_text("""let second x y = y
let overwrite a = second (a.(0) <- 7; 0) a.(0)
""")
    bad = prove("Frame.overwrite", fails=True)
    assert bad[0]["status"] == "unsupported" and "argument" in bad[0]["reason"], bad
