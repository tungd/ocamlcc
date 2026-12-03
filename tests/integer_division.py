"""Check literal division against stock OCaml over signed boundary values."""

import random
import subprocess
import sys
import tempfile
from pathlib import Path


def cases(bits):
    minimum, maximum = -(1 << (bits - 1)), (1 << (bits - 1)) - 1
    rng = random.Random(bits)
    boundary = [minimum, minimum + 1, -101, -10, -8, -7, -3, -1, 0,
                1, 2, 3, 7, 8, 10, 100, 101, maximum - 1, maximum]
    divisors = [minimum, minimum + 1, -100, -10, -8, -7, -3, -2, -1, 0,
                1, 2, 3, 4, 7, 8, 10, 100, maximum - 1, maximum]
    divisors += [rng.randint(minimum, maximum) for _ in range(16)]
    dividends = boundary + [rng.randint(minimum, maximum) for _ in range(128)]
    return divisors, dividends


def source():
    total = 0
    for kind, suffix, bits in [
        ("int", "", 63), ("Int32", "l", 32), ("Int64", "L", 64),
        ("Nativeint", "n", 64),
    ]:
        def literal(value):
            return f"({value}{suffix})"

        divisors, dividends = cases(bits)
        values = "; ".join(map(literal, dividends))
        yield f"let values_{kind} = [|{values}|]"
        for index, divisor in enumerate(divisors):
            rhs = literal(divisor)
            div = f"x / {rhs}" if not suffix else f"{kind}.div x {rhs}"
            rem = f"x mod {rhs}" if not suffix else f"{kind}.rem x {rhs}"
            yield f"let test_{kind}_{index} x ="
            if divisor:
                yield f"  let q = {div} in"
                yield f"  let r = {rem} in"
                yield f'  Printf.printf "%{suffix}d %{suffix}d\\n" q r'
            else:
                for op in (div, rem):
                    yield f'  (try ignore ({op}); assert false with Division_by_zero -> print_endline "zero");'
                yield "  ()"
            yield f"let () = Array.iter test_{kind}_{index} values_{kind}"
            total += len(dividends)
    yield f'let () = Printf.printf "checked {total} quotient/remainder pairs\\n"'


def main(occ, ocamlopt):
    with tempfile.TemporaryDirectory(prefix="ocamlcc-integer-division-") as tmp:
        fixture = Path(tmp, "division.ml")
        fixture.write_text("\n".join(source()) + "\n")
        stock, native = Path(tmp, "stock"), Path(tmp, "native")
        subprocess.run([ocamlopt, "-o", stock, fixture], check=True, timeout=120)
        expected = subprocess.check_output([stock], timeout=30).splitlines()
        for mode in ("--release", "--debug"):
            subprocess.run([occ, "build", mode, "--no-cache", fixture, "-o", native],
                           check=True, timeout=120)
            actual = subprocess.check_output([native], timeout=30).splitlines()
            for line, (want, got) in enumerate(zip(expected, actual, strict=True), 1):
                if want != got:
                    raise AssertionError(f"{mode} line {line}: expected {want}, got {got}")
            print(f"{mode}: {actual[-1].decode()}")


if __name__ == "__main__":
    main(*sys.argv[1:])
