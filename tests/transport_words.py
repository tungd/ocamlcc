"""Check scalar arithmetic in the HTTP/2 and HTTP/3 connector callbacks."""
import argparse
from pathlib import Path

from c_words import declarations, lower
from ownership_proofs import check


def script(lsquic=None):
    if lsquic:
        spec = Path(__file__).with_name("lsquic_words.smt2").read_text()
        headers = [
            ("tests/lsquic_varint.c", "vint_",
             ["vint_val2bits", "vint_size", "vint_bits2shift", "vint_write"]),
            ("tests/lsquic_varint.c", "is_valid_packno", ["is_valid_packno"]),
            ("tests/lsquic_varint.c", "h3_",
             ["h3_ping_prefix", "h3_append_octet", "h3_request_id", "h3_ping_id"]),
        ]
    else:
        spec = Path(__file__).with_suffix(".smt2").read_text()
        headers = [
            ("packages/ports/nghttp2/h2_bounds.h", "h2_",
             ["h2_header_total", "h2_read_size", "h2_frame_fits", "h2_header_left", "h2_data_skip"]),
            ("packages/ports/webs-http3/h3_bounds.h", "h3_",
             ["h3_field_fits", "h3_delay_ms", "h3_ping_prefix", "h3_append_octet",
              "h3_request_id", "h3_ping_id"]),
        ]
    definitions = []
    required = []
    for header, selector, helpers in headers:
        functions = declarations(header, selector, include_dirs=[lsquic] if lsquic else [])
        declarations_by_name = {f["name"]: f for f in functions}
        callees = set()
        for name in helpers:
            if name not in declarations_by_name:
                raise SystemExit(f"{header}: missing definition of {name}")
            word = name == "vint_write"
            definitions.append(lower(declarations_by_name[name], callees, {},
                                     project="word" if word else None,
                                     byte_window=8 if name == "h3_ping_id" else 0))
            if not word:
                callees.add(name)
            required.append(name + "_word" if word else name)
    source = spec.replace("; C HELPERS", "".join(definitions))
    for name in required:
        # A property can use a helper through another translated function.
        if f"({name} " not in source or f"({name}_ok " not in source:
            raise SystemExit(f"Missing property for {name}")
    print(f"Lowered {len(definitions)} transport definitions from Clang ASTs")
    return source


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lsquic", type=Path, help="check pinned LSQUIC headers from this directory")
    parser.add_argument("--export", type=Path, help="also save the complete SMT input")
    args = parser.parse_args()
    source = script(args.lsquic)
    if args.export:
        args.export.write_text(source)
    check(source)
