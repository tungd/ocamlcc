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
    implementation.write_text("let private_helper = 1\nlet next x = x + 1\n")
    assert json.loads(run(root, [*diff, "--json"]))["changes"] == []

    # Reading the unmodeled global keeps the public API but changes what can be checked.
    implementation.write_text("let private_helper = 1\nlet next x = x + private_helper\n")
    private = json.loads(run(root, [*diff, "--json"]))["changes"]
    assert {c["kind"] for c in private} == {"verification"}, private
    assert all(c["after"] == "unsupported" for c in private), private

    interface.write_text("val next : int -> int\n(*@ r = next x ensures r >= x *)\n")
    implementation.write_text("let next x = if x < 0 then raise Exit else x + 1\n")
    changes = json.loads(run(root, [*diff, "--json"]))["changes"]
    assert {c["kind"] for c in changes} == {"contract", "raises", "verification"}, changes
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

    # Restore clean counter edits and commit baseline with Parser + Config for capability diff tests.
    interface.write_text("val next : int -> int\n(*@ r = next x ensures r = x + 1 *)\n")
    implementation.write_text("let next x = x + 1\n")
    (src / "total.ml").write_text("let count () = Counter.next 0\n")
    (src / "config.ml").write_text('let present () = Sys.file_exists "cfg"\n')
    (src / "parser.mli").write_text("val accepts : int -> bool\n(*@ r = accepts n needs {} ensures r = (n >= 0) *)\n")
    (src / "parser.ml").write_text("let accepts n = n >= 0\n")
    (src / "main.ml").write_text("let n = Total.count ()\nlet ok = Parser.accepts 1\n")
    (root / "test/counts.ml").write_text("let () = assert (Total.count () = 1 && Parser.accepts 1)\n")
    run(root, ["git", "add", "--", "ocpkg.mod", "ocpkg.lock", "src", "test"])
    cap_rev = run(root, ["git", "write-tree"]).strip()
    cap_diff = [tool, "diff", cap_rev]

    # Introducing Config.present -> Sys.file_exists shows capabilities change with call path & test impact.
    (src / "parser.ml").write_text("let accepts n = let _ = Config.present () in n >= 0\n")
    cap_changes = json.loads(run(root, [*cap_diff, "--json"]))["changes"]
    ch = next(c for c in cap_changes if c["kind"] == "capabilities")
    assert ch["symbol"] == "Parser.accepts", ch
    assert ch["before"] == "{}" and ch["after"] == "{filesystem}", ch
    assert ch["via"] == ["Config.present -> Sys.file_exists"], ch
    assert "Main.ok" in ch["callers"] and ch["tests"] == ["counts"], ch
    cap_text = run(root, cap_diff)
    assert "Parser.accepts (capabilities)" in cap_text and "via: Config.present -> Sys.file_exists" in cap_text, cap_text

    # Repairing the lookup restores an empty diff.
    (src / "parser.ml").write_text("let accepts n = n >= 0\n")
    assert json.loads(run(root, [*cap_diff, "--json"]))["changes"] == []

    # Shadowed local Sys and unused function value stay pure ({}).
    (src / "parser.ml").write_text(
        "module Sys = struct let file_exists _ = false end\nlet accepts n =\n  let _ = Stdlib.Sys.file_exists in\n  let _ = Sys.file_exists \"x\" in\n  n >= 0\n"
    )
    shadow_changes = json.loads(run(root, [*cap_diff, "--json"]))["changes"]
    assert not any(c["kind"] == "capabilities" for c in shadow_changes), shadow_changes

    # Pure mutual recursion stays {}, whereas opaque callback reports incomplete capabilities.
    (src / "parser.ml").write_text(
        "let rec even n = if n = 0 then true else odd (n - 1)\nand odd n = if n = 0 then false else even (n - 1)\nlet accepts n = even n && n >= 0\n"
    )
    rec_changes = json.loads(run(root, [*cap_diff, "--json"]))["changes"]
    assert not any(c["kind"] == "capabilities" for c in rec_changes), rec_changes

    (src / "parser.ml").write_text(
        "let invoke f n = f n\nlet accepts n = invoke (fun x -> x >= 0) n\n"
    )
    # Note: here `Parser.invoke` (higher-order taking a callback) is private or exported?
    # Better: export `apply` or switch `Parser.accepts` to call an opaque callback via a parameter!
    (src / "parser.mli").write_text(
        "val accepts : int -> bool\nval check_with : (int -> bool) -> int -> bool\n"
    )
    run(root, ["git", "add", "--", "src/parser.mli"])
    (src / "parser.ml").write_text(
        "let accepts n = n >= 0\nlet check_with f n = f n\n"
    )
    run(root, ["git", "add", "--", "src/parser.ml"])
    cb_rev = run(root, ["git", "write-tree"]).strip()
    (src / "parser.ml").write_text(
        "let accepts n = n >= 0\nlet check_with f n = if f n then Config.present () else false\n"
    )
    cb_changes = json.loads(run(root, [tool, "diff", cb_rev, "--json"]))["changes"]
    assert any(
        c["symbol"] == "Parser.check_with"
        and c["kind"] == "capabilities"
        and c["before"] == "{} (incomplete)"
        and c["after"] == "{filesystem} (incomplete)"
        for c in cb_changes
    ), cb_changes

    (root / "ocpkg.lock").write_text((root / "ocpkg.lock").read_text() + "\n")
    assert "different dependencies or locks" in run(root, diff, fails=True)


with tempfile.TemporaryDirectory(prefix="ocpkg-review-test-") as tmp:
    check(Path(sys.argv[1]).resolve(), Path(tmp))
