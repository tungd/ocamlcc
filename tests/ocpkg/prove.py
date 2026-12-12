"""Exercise the real typed workspace and solver against the design examples."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(prefix="ocpkg-prove-") as tmp:
    root = Path(tmp)

    def cli(*args, fails=False):
        result = subprocess.run([tool, *args], cwd=root, text=True, capture_output=True,
                                env=dict(os.environ, OCPKG_CACHE=str(root / "cache")),
                                timeout=90)
        assert (result.returncode != 0) == fails, (args, result.stdout, result.stderr)
        return result.stdout

    def prove(*args, fails=False):
        return json.loads(cli("prove", "--json", *args, fails=fails))["obligations"]

    cli("init", "proofs")
    impl = root / "src" / "math.ml"
    spec = root / "src" / "math.mli"
    spec.write_text("""val midpoint : int -> int -> int
(*@ r = midpoint low high
    requires 0 <= low <= high
    ensures low <= r <= high
    ensures r - low = (high - low) / 2 *)
""")
    impl.write_text("let midpoint x y = (x + y) / 2\n")
    bad = prove("Math.midpoint", fails=True)
    witness = next(o for o in bad if o["status"] == "counterexample")
    assert witness["location"]["start"]["line"] == 4 and witness["int_bits"] == 63, witness
    assert int(witness["inputs"]["low"]) + int(witness["inputs"]["high"]) >= 2**62, witness
    impl.write_text("let midpoint x y = x + (y - x) / 2\n")
    good = prove("--export", "proofs")
    assert len([o for o in good if o["kind"] == "ensures"]) == 2, good
    assert all(o["status"] == "proved" for o in good), good
    assert list((root / "proofs").glob("*.smt2"))
    spec.write_text("""val edge : int array -> int -> int
(*@ r = edge a i ensures i < 0 -> r = 0 *)
""")
    edge = """let edge (a : int array) i =
  if i >= 0 && i <= 1073741823 && i + 1 < Array.length a
  then a.(i + 1) else 0
"""
    impl.write_text(edge)
    native = prove()
    assert any(o["kind"] == "bounds" and o["status"] == "proved" for o in native), native
    embedded = prove("--target", "embedded", fails=True)
    bad = next(o for o in embedded if o["status"] == "counterexample")
    assert bad["kind"] == "bounds" and bad["inputs"]["i"] == "1073741823", bad
    assert bad["location"]["start"]["line"] == 3, bad
    impl.write_text(edge.replace("i + 1 < Array.length a", "i < Array.length a - 1"))
    prove("--target", "embedded")
    assert all(o["cached"] for o in prove("--target", "embedded"))
    impl.write_text(impl.read_text() + "let unrelated = 4\n")
    assert all(o["cached"] for o in prove("--target", "embedded"))
    spec.write_text("""val resolve : int option -> int
(*@ r = resolve x
    ensures Option.is_some x -> r = Option.get x
    ensures not (Option.is_some x) -> r = 0 *)
""")
    impl.write_text("let resolve x = match x with Some n -> n | None -> 0\n")
    prove()
    impl.write_text("let resolve x = match x with Some n -> n | None -> 1\n")
    assert any(o["inputs"].get("x.is_some") == "false" for o in prove(fails=True))
