"""Check a selected caller against the typed body of a dependency."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(prefix="ocpkg-imported-values-") as tmp:
    root = Path(tmp)
    lib = root / "helper"
    src = root / "src"
    lib.mkdir()
    src.mkdir()
    (root / "ocpkg.mod").write_text(
        "module app\nkind static\nsource src\npath helper => ./helper\n")
    (lib / "ocpkg.mod").write_text("module helper\nkind static\nsource .\n")
    spec = lib / "helper.mli"
    body = lib / "helper.ml"
    spec.write_text("""val inc : int -> int
(*@ r = inc x requires 0 <= x < 100 ensures r = x + 1 *)
""")
    body.write_text("let inc x = x + 1\n")
    (src / "use.mli").write_text("""val twice : int -> int
(*@ r = twice x requires 0 <= x < 99 ensures r = x + 2 *)
""")
    (src / "use.ml").write_text("let twice x = Helper.inc (Helper.inc x)\n")

    def cli(*args, fails=False):
        result = subprocess.run(
            [tool, *args], cwd=root, text=True, capture_output=True, timeout=180,
            env=dict(os.environ, OCPKG_CACHE=str(root / "cache")))
        assert result.returncode == int(fails), (args, result.stdout, result.stderr)
        return result.stdout

    def prove(target, **kw):
        data = cli("prove", "--target", target, "--json", "Use.twice", **kw)
        checks = json.loads(data)["obligations"]
        assert {c["symbol"] for c in checks} == {"Use.twice"}
        return checks

    cli("tidy")
    for target in ["native", "embedded"]:
        checks = prove(target)
        assert all(c["status"] == "proved" for c in checks), checks
        assert sum(c["kind"] == "call requires" for c in checks) == 2, checks
    cli("build", "--verification", "error")
    body.write_text("let inc x = x + 2\n")
    for target in ["native", "embedded"]:
        checks = prove(target, fails=True)
        assert any(c["status"] == "blocked" and "Helper.inc" in c["reason"]
                   and "counterexample" in c["reason"] for c in checks), checks
    problems = json.loads(cli("check", "--verification", "error", "--json", fails=True))
    assert any("Helper.inc" in d["message"] for d in problems["diagnostics"]), problems
    cli("build", "--verification", "error", fails=True)

    # The target is the caller's target. A native success cannot stand in
    # for a failing embedded proof. Changing only the contract must reach a
    # caller even when its source and the library CMI have not changed.
    body.write_text("let inc x = x + 1\n")
    spec.write_text(spec.read_text().replace("x < 100", "x <= 1073741823"))
    prove("native")
    failed = prove("embedded", fails=True)
    assert any("contract overflow" in c["reason"] for c in failed), failed
    spec.write_text(spec.read_text().replace("x <= 1073741823", "x < 50"))
    bad = prove("native", fails=True)
    assert any(c["kind"] == "call requires" and c["status"] == "counterexample"
               and int(c["inputs"]["x"]) >= 50 for c in bad), bad

    # Native declarations have no OCaml implementation. Reliance on their
    # value contract must stay conditional, including via an ordinary helper.
    spec.write_text("""val inc : int -> int
(*@ r = inc x requires 0 <= x < 100 ensures r = x + 1 *)
""")
    body.write_text('external inc : int -> int = "test_native_increment"\n')
    (src / "use.mli").write_text((src / "use.mli").read_text() + """
val relay : int -> int
(*@ r = relay x requires 0 <= x < 99 ensures r = x + 2 *)
""")
    (src / "use.ml").write_text((src / "use.ml").read_text() + "let relay x = twice x\n")
    relay = json.loads(cli("prove", "Use.relay", "--json"))["obligations"]
    post, = [c for c in relay if c["kind"] == "ensures"]
    assert post["status"] == "conditional", post
    assert len(post["assumptions"]) == 1 and "test_native_increment" in post["assumptions"][0], post
    cli("check", "--verification", "error", fails=True)
    # Unmodeled OCaml bodies cannot become assumptions.
    body.write_text("let inc x = let cell = ref x in !cell + 1\n")
    assert any(c["status"] == "blocked" and "unsupported" in c["reason"]
               for c in prove("native", fails=True))
