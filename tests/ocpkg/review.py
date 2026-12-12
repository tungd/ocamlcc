"""Compare a Git source snapshot with uncommitted edits using the real CLI."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


def run(root, argv, *, fails=False):
    result = subprocess.run(
        argv, cwd=root, capture_output=True, text=True, timeout=180,
        env=dict(os.environ, OCPKG_CACHE=str(root / "cache"), OCPKG_JOBS="1"),
    )
    assert (result.returncode != 0) == fails, (argv, result.stdout, result.stderr)
    return result.stderr if fails else result.stdout


def check(tool, root):
    run(root, [tool, "init", "counter"])
    src = root / "src"
    interface = src / "counter.mli"
    implementation = src / "counter.ml"
    interface.write_text("val next : int -> int\n(*@ r = next x ensures r = x + 1 *)\n")
    implementation.write_text("let next x = x + 1\n")
    (src / "total.ml").write_text("let count () = Counter.next 0\n")
    (src / "main.ml").write_text("let n = Total.count ()\n")
    with (root / "ocpkg.mod").open("a") as manifest:
        manifest.write("test counts test/counts.ml\n")
    (root / "test").mkdir()
    (root / "test/counts.ml").write_text("let () = assert (Total.count () = 1)\n")
    run(root, ["git", "init", "-q"])
    run(root, ["git", "add", "--", "ocpkg.mod", "ocpkg.lock", "src", "test"])
    revision = run(root, ["git", "write-tree"]).strip()
    diff = [tool, "diff", revision]

    interface.write_text("val next : int -> int\n(*@ r = next x\n    ensures r = x+1 *)\n")
    implementation.write_text("let private_helper = 1\nlet next x = x + private_helper\n")
    assert json.loads(run(root, [*diff, "--json"]))["changes"] == []

    interface.write_text("val next : int -> int\n(*@ r = next x ensures r >= x *)\n")
    implementation.write_text("let next x = if x < 0 then raise Exit else x + 1\n")
    changes = json.loads(run(root, [*diff, "--json"]))["changes"]
    assert {c["kind"] for c in changes} == {"contract", "raises"}, changes
    for change in changes:
        assert change["symbol"] == "Counter.next", change
        assert {"Total.count", "Main.n"} <= set(change["callers"]), change
        assert change["tests"] == ["counts"], change
    summary = run(root, diff)
    assert "Counter.next (contract)" in summary and "tests: counts" in summary, summary

    (src / "total.ml").write_text("let count () = Counter.next 0\nlet reset = true\n")
    changes = json.loads(run(root, [*diff, "--json"]))["changes"]
    assert any(c["symbol"] == "Total.reset" and c["kind"] == "api"
               and c["before"] is None and "bool" in c["after"] for c in changes), changes
    assert "reset" in (src / "total.ml").read_text()
    run(root, [tool, "diff", "missing-review-revision"], fails=True)
    (root / "ocpkg.lock").write_text((root / "ocpkg.lock").read_text() + "\n")
    assert "different dependencies or locks" in run(root, diff, fails=True)


with tempfile.TemporaryDirectory(prefix="ocpkg-review-test-") as tmp:
    check(Path(sys.argv[1]).resolve(), Path(tmp))
