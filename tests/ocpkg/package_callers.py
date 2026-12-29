"""Check the shipped worker and archive call sites at both arithmetic widths."""
from collections import Counter
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
lib = Path(__file__).resolve().parents[2] / "lib"
with tempfile.TemporaryDirectory(prefix="ocpkg-package-callers-") as tmp:
    root = Path(tmp)
    src = root / "src"
    src.mkdir()
    (root / "ocpkg.mod").write_text(
        "module readers\nkind static\nsource src\nsnapshot default\nrequire arc-unix 0.1.0\n")
    for name in ("pkg_bounds", "pkg_parallel", "pkg_archive", "ocpkg_types", "ocpkg_format",
                 "sys_util", "sha256", "digest_index", "build_cache", "digraph"):
        for path in lib.glob(name + ".ml*"):
            if path.suffix in (".mli", ".ml"):
                shutil.copyfile(path, src / path.name)

    def run(*args, fails=False):
        p = subprocess.run([tool, *args], cwd=root, text=True, capture_output=True, timeout=180,
                           env=dict(os.environ, OCPKG_CACHE=str(root / "cache")))
        if args[0] != "prove":
            assert p.returncode == int(fails), (args, p.stderr)
            return p.stdout
        assert p.stdout, (args, p.stderr)
        found = json.loads(p.stdout)["obligations"]
        failures = [(o["symbol"], o["kind"], o["status"], o["reason"]) for o in found
                    if o["status"] != "proved"]
        assert p.returncode == int(fails), (args, failures, p.stderr)
        assert fails or not failures, failures
        return found

    run("tidy")
    run("vendor", "--offline")
    for target in ("native", "embedded"):
        findings = run("prove", "--target", target, "--json")
        calls = Counter((f["symbol"], f["via"][0]) for f in findings if f["kind"] == "call requires")
        assert calls == {
            ("Pkg_parallel.write_all", "Pkg_bounds.advance"): 1,
            ("Pkg_parallel.drain_frames", "Pkg_bounds.advance"): 1,
            ("Pkg_archive.Reader.reserve", "Pkg_bounds.advance"): 1,
            ("Pkg_archive.octal", "Pkg_bounds.octal_digit"): 3,
            ("Pkg_archive.Pax.parse", "Pkg_bounds.pax_end"): 1,
            ("Pkg_archive.Reader.discard_padding", "Pkg_bounds.padding"): 1,
        }, calls
        print(target, sum(calls.values()), "worker and archive preconditions proved")
    run("check", "--verification", "error")
    # A changed bound at the caller must lose the proof even on a warm cache.
    archive = src / "pkg_archive.ml"
    original = archive.read_text()
    for name, guard, replacement in [
        ("Reader.discard_padding", "size < 0 || size > maximum_size", "size < 0"),
        ("octal", "digit >= 8", "digit > 8"),
        ("Pax.parse", "after_num >= size", "after_num > size"),
    ]:
        assert original.count(guard) == 1
        archive.write_text(original.replace(guard, replacement))
        findings = run("prove", "Pkg_archive." + name, "--json", fails=True)
        assert any(c["kind"] == "call requires" and c["status"] == "unsupported"
                   and not c["inputs"] for c in findings), findings
    archive.write_text(original)
    run("check", "--verification", "error")
