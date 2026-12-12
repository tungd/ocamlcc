"""Check both target instantiations of the bounds validation rules."""
from pathlib import Path

from ownership_proofs import check


if __name__ == "__main__":
    rules = Path(__file__).with_suffix(".smt2").read_text()
    for bits in (31, 63):
        print(f"Signed {bits}-bit bounds validation")
        check(rules.replace("; TARGET", "(assert native)" if bits == 63
                            else "(assert (not native))"))
