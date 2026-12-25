"""Prove package worker and tar arithmetic at both word sizes."""
from typed_proofs import check_module


for bits, examples in check_module(
    "lib/pkg_bounds.ml",
    {"Pkg_bounds.advance": 4, "Pkg_bounds.padding": 2,
     "Pkg_bounds.octal_digit": 3, "Pkg_bounds.pax_end": 3},
    [("used > limit - size", "used + size > limit"),
     ("(512 - size mod 512) mod 512", "512 - size mod 512"),
     ("(limit - digit) / 8", "limit / 8"),
     ("length > size - at", "length >= size - at")],
):
    w = examples["Pkg_bounds.advance"]
    assert int(w["used"]) + int(w["size"]) >= 2**(bits - 1), w
    assert int(examples["Pkg_bounds.padding"]["size"]) % 512 == 0
    w = examples["Pkg_bounds.octal_digit"]
    assert int(w["current"]) * 8 + int(w["digit"]) > int(w["limit"]), w
    w = examples["Pkg_bounds.pax_end"]
    assert int(w["at"]) + int(w["length"]) == int(w["size"]), w
