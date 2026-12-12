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
