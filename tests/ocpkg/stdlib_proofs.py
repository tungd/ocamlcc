"""Prove the shipped slice arithmetic with ocpkg, then challenge each contract."""
from typed_proofs import check_module


for bits, examples in check_module(
    "stdlib/camlinternalSlice.ml",
    {"CamlinternalSlice.valid": 2, "CamlinternalSlice.valid_nonempty": 2,
     "CamlinternalSlice.take": 4, "CamlinternalSlice.grow": 3},
    [("pos <= capacity - len", "pos + len <= capacity"),
     ("len < available", "len > available"),
     ("capacity > limit - capacity", "capacity + capacity > limit")],
    blocked={"CamlinternalSlice.valid_nonempty": "CamlinternalSlice.valid"},
):
    witness = examples["CamlinternalSlice.valid"]
    assert int(witness["pos"]) + int(witness["len"]) >= 2**(bits - 1), witness
    witness = examples["CamlinternalSlice.take"]
    assert int(witness["len"]) != int(witness["limit"]) - int(witness["cur"]), witness
    witness = examples["CamlinternalSlice.grow"]
    assert int(witness["capacity"]) * 2 >= 2**(bits - 1), witness
