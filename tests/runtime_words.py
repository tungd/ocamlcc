"""Check arithmetic from the actual ARC, embedded and arc-unix C sources."""
import argparse
from pathlib import Path

from c_words import declarations, lower, table
from ownership_proofs import check


def script():
    header = "runtime/arc_internal.h"
    unix = "packages/ports/arc-unix/unix_stubs.c"
    kernels = [
        (header, "slice_in_bounds", ["slice_in_bounds"]),
        (header, "tag_int", ["tag_int"]),
        (header, "is_heap_ptr", ["is_heap_ptr"]),
        (header, "is_unscanned_leaf_tag", ["is_unscanned_leaf_tag"]),
        (header, "raw_scan_fields", ["raw_scan_fields"]),
        (header, "arc_scan_bit_available", ["arc_scan_bit_available"]),
        (header, "arc_decode_scan", ["arc_decode_scan"]),
        ("runtime/primitives.c", "reachable_block_words", ["reachable_block_words"]),
        ("runtime/fiber.c", "shadow_", ["shadow_required", "shadow_grow"]),
        (header, "size_class_for", ["size_class_for"]),
        (header, "align_up_large", ["align_up_large"]),
        (unix, "integer", ["integer"]),
        (unix, "number", ["number"]),
        (unix, "ocaml_int_fits", ["ocaml_int_fits"]),
        (unix, "transfer_size", ["transfer_size"]),
        (unix, "io_result", ["io_result"]),
        ("runtime/embedded/ocamlcc_embedded.h", "ocamlcc_embedded_",
         ["ocamlcc_embedded_" + op for op in
          "fits_int int to_int add sub mul div mod and or xor neg offset lsl lsr asr not isint compare_ints isout".split()]),
    ]
    spec = Path(__file__).with_suffix(".smt2").read_text()
    classes, = declarations(header, "k_class_sizes")
    lookup, sizes = table(classes)
    definitions = [lookup, f"(define-fun num_classes () (_ BitVec 32) (_ bv{len(sizes)} 32))\n"]
    callees = {}
    count = 0
    for path, selector, names in kernels:
        definitions.append(f"; {path}\n")
        embedded = "/embedded/" in path
        decls = {f["name"]: f for f in declarations(path, selector, embedded=embedded)}
        local = callees.setdefault(path, set())
        tables = {classes["name"]: sizes} if path == header else {}
        for name in names:
            if name not in decls or f"({name} " not in spec or f"({name}_ok " not in spec:
                raise SystemExit(f"{path}: missing definition or property for {name}")
            trapping = name in ("ocamlcc_embedded_div", "ocamlcc_embedded_mod")
            definitions.append(lower(decls[name], local, tables, embedded=embedded, trapping=trapping))
            if not trapping:
                local.add(name)
            count += 1
    primitives = "runtime/primitives.c"
    definitions.append(f"; {primitives} (initial rejection conditions only)\n")
    guards = ["arc_alloc_bytes", "arc_alloc_array"]
    for name in guards:
        function, = declarations(primitives, name)
        if function["name"] != name or f"({name}_reject " not in spec or f"({name}_reject_ok " not in spec:
            raise SystemExit(f"{primitives}: missing definition or property for {name}")
        definitions.append(lower(function, set(), {}, project="guard"))
    print(f"Lowered {count} C functions and {len(guards)} allocation guards from Clang ASTs")
    return spec.replace("; C HELPERS", "".join(definitions))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--export", type=Path, help="also save the complete SMT input")
    args = parser.parse_args()
    source = script()
    if args.export:
        args.export.write_text(source)
    check(source)
