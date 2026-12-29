"""Check shipped OCaml functions and challenge their contracts in a scratch workspace."""
from collections import Counter
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


def check_module(source, ensures, mutations, *, blocked=None):
    source = Path(__file__).resolve().parents[2] / source
    tool = Path(sys.argv[1]).resolve()
    original = source.read_text()
    broken = original
    for before, after in mutations:
        assert broken.count(before) == 1, (source, before)
        broken = broken.replace(before, after)
    with tempfile.TemporaryDirectory(prefix="typed-proofs-") as tmp:
        root = Path(tmp)
        (root / "ocpkg.mod").write_text("module typed-proofs\nkind static\nsource src\n")
        impl = root / "src" / source.name
        impl.parent.mkdir()
        shutil.copyfile(source.with_suffix(".mli"), impl.with_suffix(".mli"))
        impl.write_text(original)
        env = dict(os.environ, OCPKG_CACHE=str(root / "cache"))
        env.pop("OCC_CACHE", None)
        subprocess.run([tool, "tidy"], cwd=root, env=env, check=True, timeout=60)

        def prove(target, text, *, mutation=False):
            impl.write_text(text)
            result = subprocess.run(
                [tool, "prove", "--target", target, "--json"], cwd=root, text=True,
                env=env, capture_output=True, timeout=120,
            )
            if (result.returncode != 0) != mutation or not result.stdout:
                raise SystemExit(result.stdout + result.stderr)
            return json.loads(result.stdout)["obligations"]

        for target, bits in [("native", 63), ("embedded", 31)]:
            checks = prove(target, original)
            assert all(o["int_bits"] == bits and o["status"] == "proved" for o in checks), checks
            post = Counter(o["symbol"] for o in checks if o["kind"] == "ensures")
            assert post == ensures, post
            print(f"{source.name} ({bits}-bit): {len(checks)} obligations proved")
            failures = prove(target, broken, mutation=True)
            examples = {o["symbol"]: o["inputs"] for o in failures
                        if o["status"] == "counterexample" and o["int_bits"] == bits}
            blocked_calls = {o["symbol"]: o["via"][0] for o in failures
                             if o["kind"] == "call" and o["status"] == "blocked" and o["via"]}
            assert blocked_calls == (blocked or {}), failures
            assert examples.keys() == post.keys() - blocked_calls.keys(), failures
            print(f"Rejected mutations: {examples}")
            yield bits, examples
