"""A wrapped dependency can carry verified value contracts in a sparse pack."""
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "tools"))
from package_source import tree_hash


tool = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(prefix="ocpkg-sidecar-values-") as tmp:
    root = Path(tmp)
    src = root / "src"
    dep = root / "catalog/offset"
    packs = root / "catalog/contracts"
    pack = packs / "offset/1"
    src.mkdir()
    dep.mkdir(parents=True)
    pack.mkdir(parents=True)
    (root / "ocpkg.mod").write_text(
        "module app\nkind static\nsource src\nsnapshot catalog/test.snap\nrequire offset 1\n")
    (src / "use.mli").write_text("""val next : int -> int
(*@ r = next n requires 0 <= n < 50 ensures r = n + 1 *)
""")
    (src / "use.ml").write_text("module O = Arithmetic.Offset\nlet next n = O.inc n\n")
    (dep / "offset.mli").write_text("val inc : int -> int\n")
    (pack / "offset.mlc").write_text(
        "val inc : int -> int\n(*@ r = inc x requires 0 <= x < 100 ensures r = x + 1 *)\n")

    def cli(*args, fails=False):
        p = subprocess.run([tool, *args], cwd=root, text=True, capture_output=True, timeout=180,
                           env=dict(os.environ, OCPKG_CACHE=str(root / "cache")))
        assert p.returncode == int(fails), (args, p.stdout, p.stderr)
        return p.stdout

    def publish(increment):
        if increment is None:
            native = 'external inc : int -> int = "test_native_step"\n'
            (dep / "offset.mli").write_text(native)
            (dep / "offset.ml").write_text(native)
        else:
            (dep / "offset.ml").write_text(f"let inc x = x + {increment}\n")
        recipe = f"""schema 1

pkg offset 1
  local offset
  tree {tree_hash(dep)}
  wrapped Arithmetic
  export Offset
  file offset.ml <= offset.ml
  file offset.mli <= offset.mli
"""
        (root / "catalog/test.snap").write_text(recipe)
        digest = hashlib.sha256(recipe.encode()).hexdigest()
        (packs / "index").write_text(f"schema 1\npack offset 1 {digest} 1 r1 contracts/offset/1 {tree_hash(pack)}\n")
        cli("tidy")
        cli("vendor", "--offline")
        assert "contracts_pack" in cli("query", "offset")

    def verify(broken):
        for target in ("embedded", "native"):
            out = cli("prove", "Use.next", "--json", "--target", target, fails=broken)
            checks = json.loads(out)["obligations"]
            call, = [c for c in checks if c["kind"] == "call"]
            assert call["via"] == ["Arithmetic.Offset.inc"], call
            assert call["status"] == ("blocked" if broken else "proved"), call
            if broken:
                assert "counterexample" in call["reason"], call
        cli("check", "--verification", "error", fails=broken)

    for n in (1, 2, 1):
        publish(n)
        verify(n == 2)
    # An explicit external can be visible in the compiled interface.
    # It still needs its pack, and the assumption must reach the caller.
    publish(None)
    conditional = json.loads(cli("prove", "Use.next", "--json"))["obligations"]
    post, = [c for c in conditional if c["kind"] == "ensures"]
    assert post["status"] == "conditional" and "test_native_step" in post["reason"], post
    print("Verified a wrapped sparse contract across dependency breakage and repair")
