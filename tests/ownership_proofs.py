"""Check named safety properties and their deliberate mutations using Z3."""
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys


def check(source):
    queries = re.findall(r"^\(check-sat\) ; (proof|witness) (\S+)$", source, re.M)
    proofs = [name for kind, name in queries if kind == "proof"]
    witnesses = [name for kind, name in queries if kind == "witness"]
    if not proofs or len(proofs) != len(set(proofs)) or proofs != witnesses:
        raise SystemExit("Expected a named proof and mutation witness per rule")
    solver = os.environ.get("OCC_Z3") or shutil.which("z3")
    if not solver:
        solver = Path(__file__).resolve().parents[1] / "build/bin/z3"
    try:
        result = subprocess.run([solver, "-in", "-smt2"], input=source,
                                capture_output=True, text=True, timeout=30)
    except (OSError, subprocess.TimeoutExpired) as error:
        raise SystemExit(str(error)) from error
    answers = result.stdout.splitlines()
    if result.returncode or result.stderr or len(answers) != len(queries):
        raise SystemExit(f"Unexpected solver response ({result.returncode})\n"
                         f"{result.stdout}{result.stderr}")
    for (kind, name), answer in zip(queries, answers):
        expected = "unsat" if kind == "proof" else "sat"
        if answer != expected:
            raise SystemExit(f"{name} {kind} expected {expected}, got {answer}")
        print(name, kind, answer)


if __name__ == "__main__":
    path = Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).with_suffix(".smt2")
    check(path.read_text())
