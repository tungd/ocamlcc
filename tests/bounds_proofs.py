"""Instantiate bounds and library rules at both OCaml integer widths."""
from pathlib import Path
import sys

from ownership_proofs import check


def check_targets(path):
    rules = path.read_text()
    if rules.count("; TARGET") != 1:
        raise SystemExit(f"{path}: expected a single target selection")
    for bits in (31, 63):
        print(f"{path.stem}: signed {bits}-bit integers")
        check(rules.replace("; TARGET", "(assert native)" if bits == 63
                            else "(assert (not native))"))


if __name__ == "__main__":
    check_targets(Path(sys.argv[1]) if len(sys.argv) > 1 else Path(__file__).with_suffix(".smt2"))
