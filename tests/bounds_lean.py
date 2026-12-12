"""Check preservation, then ensure a first-byte-only mutation fails in Lean."""
import os
from pathlib import Path
import subprocess
import tempfile


def check(path):
    lean = os.environ.get("OCC_LEAN") or "lean"
    run = subprocess.run([lean, "-j1", "-DwarningAsError=true", path],
                         capture_output=True, text=True, timeout=90)
    return run.returncode, run.stdout + run.stderr


if __name__ == "__main__":
    source = Path(__file__).resolve().parents[1] / "proofs" / "Bounds.lean"
    code, output = check(source)
    if code:
        raise SystemExit(output)
    print("Lean checked bounds-check elimination and exception preservation")
    original = source.read_text()
    rule = "replay facts .length i (-w.size) cert.upper"
    if original.count(rule) != 1:
        raise SystemExit("Could not identify the checked upper-bound rule")
    with tempfile.TemporaryDirectory(prefix="bounds-proof-") as directory:
        path = Path(directory) / "Mutated.lean"
        path.write_text(original.replace(rule, "replay facts .length i (-1) cert.upper"))
        code, output = check(path)
        if not code or "omega could not prove" not in output:
            raise SystemExit("Expected a failed safety proof\n" + output)
    print("Lean rejected the first-byte-only mutation")
