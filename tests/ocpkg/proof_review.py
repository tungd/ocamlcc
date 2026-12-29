"""Compare proof outcomes across Git snapshots without changing a public API."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(prefix="ocpkg-proof-review-") as tmp:
    root = Path(tmp)

    def run(*args, **env):
        p = subprocess.run(args, cwd=root, text=True, capture_output=True, timeout=180,
                           env=dict(os.environ, OCPKG_CACHE=str(root / "cache"), **env))
        assert p.returncode == 0, (args, p.stdout, p.stderr)
        return p.stdout

    def snapshot():
        run("git", "add", "--", "ocpkg.mod", "ocpkg.lock", "src", "test")
        return run("git", "write-tree").strip()

    def proofs(rev, *args):
        result = json.loads(run(tool, "diff", rev, "--json", *args))
        return [c for c in result["changes"] if c["kind"] == "verification"]

    run(tool, "init", "frames")
    run("git", "init", "-q")
    src = root / "src"
    frame = src / "frame.ml"
    spec = """val stop : int -> int -> int option
(*@ r = stop size avail
    requires 0 <= avail
    ensures Option.is_some r -> 4 <= Option.get r <= avail
    ensures Option.is_some r -> Option.get r - 4 = size *)
"""
    (src / "frame.mli").write_text(spec)
    safe = "let stop size avail = if size < 0 || 4 > avail - size then None else Some (4 + size)\n"
    frame.write_text(safe)
    (src / "parse.mli").write_text(spec)
    (src / "parse.ml").write_text("let stop size avail = Frame.stop size avail\n")
    (src / "main.ml").write_text("let result = Parse.stop 7 20\n")
    with (root / "ocpkg.mod").open("a") as manifest:
        manifest.write("test frames test/frames.ml\n")
    (root / "test").mkdir()
    (root / "test/frames.ml").write_text("let () = assert (Parse.stop 7 20 = Some 11)\n")
    good = snapshot()
    frame.write_text(safe.replace("4 > avail - size", "4 + size > avail"))
    changes = proofs(good)
    assert {(c["symbol"], c["int_bits"]) for c in changes} == {
        (name, bits) for name in ("Frame.stop", "Parse.stop") for bits in (31, 63)
    }, changes
    for c in changes:
        assert c["before"] == "proved" and c["tests"] == ["frames"], c
        if c["symbol"] == "Frame.stop":
            assert c["after"] == "counterexample" and c["obligation"] == "contract overflow", c
            assert int(c["inputs"]["size"]) + 4 > (1 << (c["int_bits"] - 1)) - 1, c
            assert c["location"]["file"] == "src/frame.mli", c
            assert {"Parse.stop", "Main.result"} <= set(c["callers"]), c
        else:
            assert c["after"] == "blocked" and c["via"] == ["Frame.stop"], c
            assert c["location"]["file"] == "src/parse.ml", c
    for flag in ([], ["--compact"]):
        out = run(tool, "diff", good, *flag)
        assert "31-bit" in out and "63-bit" in out and "size=" in out, out
    assert {c["int_bits"] for c in proofs(good, "--target", "embedded")} == {31}
    bad = snapshot()
    # Source positions, cache hits and model choice alone are not changes.
    frame.write_text("\n" + frame.read_text())
    assert proofs(bad) == []
    frame.write_text(safe)
    fixed = proofs(bad, "--target", "native")
    repair, = [c for c in fixed if c["symbol"] == "Frame.stop"]
    assert repair["before"] == "counterexample" and repair["after"] == "proved", repair
    assert repair["side"] == "before" and "size" in repair["inputs"], repair
    assert "ocpkg-review-" not in json.dumps(fixed), fixed
    assert proofs(good) == []

    unavailable = {"OCC_Z3": "missing-review-solver"}
    missing = json.loads(run(tool, "diff", good, "--json", **unavailable))
    assert missing["changes"] == [] and "Z3" in str(missing["verification_notes"]), missing
    assert "Z3" in run(tool, "diff", good, "--compact", **unavailable)

    # Capability and ownership checks are target independent.
    (src / "probe.mli").write_text("val allowed : int -> bool\n(*@ r = allowed n needs {} *)\n")
    (src / "probe.ml").write_text("let allowed n = n >= 0\n")
    cap_rev = snapshot()
    (src / "probe.ml").write_text('let allowed _ = Sys.file_exists "config"\n')
    conflict, = proofs(cap_rev)
    assert conflict["obligation"] == "needs" and conflict["after"] == "conflict", conflict
    assert conflict["via"] == ["Sys.file_exists"] and conflict["int_bits"] is None, conflict

    (src / "probe.mli").write_text("val finish : in_channel -> unit\n(*@ u = finish ch closes {ch} *)\n")
    (src / "probe.ml").write_text("let finish ch = close_in ch\n")
    resource_rev = snapshot()
    (src / "probe.ml").write_text("let finish ch = close_in ch; close_in ch\n")
    conflict, = proofs(resource_rev)
    assert conflict["obligation"] == "resource" and "double close" in conflict["reason"], conflict

    # A change visible on just one target should appear with the default options.
    (src / "probe.mli").write_text(
        "val ok : int -> bool\n(*@ r = ok x requires 0 <= x <= 1073741823 ensures r *)\n")
    (src / "probe.ml").write_text("let ok _ = true\n")
    wide_rev = snapshot()
    (src / "probe.ml").write_text("let ok x = x + 1 > x\n")
    narrow, = proofs(wide_rev)
    assert narrow["int_bits"] == 31 and narrow["inputs"] == {"x": "1073741823"}, narrow
    assert proofs(wide_rev, "--target", "native") == []

    # Two distinct failing clauses are still two facts even when their
    # verdict and obligation kind agree. Reformatting alone has no effect.
    (src / "probe.mli").write_text(
        "val ok : int -> int\n(*@ r = ok x ensures r >= 0 ensures r <= 0 *)\n")
    (src / "probe.ml").write_text("let ok _ = 1\n")
    one_failure = snapshot()
    (src / "probe.ml").write_text("let ok _ = -1\n")
    changed, = proofs(one_failure, "--target", "native")
    assert changed["after"] == changed["before"] == "counterexample", changed
    assert changed["obligation"] == "ensures", changed
    second_failure = snapshot()
    (src / "probe.mli").write_text("\n" + (src / "probe.mli").read_text())
    assert not proofs(second_failure)

    # Anonymous initializer names should survive line movement.
    (src / "probe.ml").write_text("let ok _ = 0\nlet () = ignore (Parse.stop 7 20)\n")
    with_init = snapshot()
    (src / "probe.ml").write_text("\n" + (src / "probe.ml").read_text())
    assert not proofs(with_init)
