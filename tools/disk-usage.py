#!/usr/bin/env python3
"""Measure compiler build/ and shared OCPKG_CACHE disk usage without modifying files."""

import argparse
from collections import defaultdict
import hashlib
import json
import os
from pathlib import Path


def resolve_cache_dir():
    override = os.environ.get("OCPKG_CACHE")
    if override:
        return Path(override)
    xdg = os.environ.get("XDG_CACHE_HOME")
    if xdg:
        return Path(xdg) / "ocpkg"
    return Path.home() / ".cache" / "ocpkg"


def classify_build(rel_parts):
    if len(rel_parts) >= 2 and rel_parts[0] == "host" and rel_parts[1] in ("test", "lib", "bin"):
        return f"build_host/{rel_parts[1]}"
    if rel_parts and rel_parts[0] in ("rt", "asan", "tsan", "stdlib", "qbe", "examples", "bootstrap"):
        return f"build_{rel_parts[0]}"
    return "build_other"


def classify_cache(rel_parts):
    if not rel_parts:
        return "cache_other"
    top = rel_parts[0]
    if top == "archives":
        return "cache_archives"
    if top in ("pkg", "path-unit"):
        return "cache_packages"
    if top == "unit":
        return "cache_units"
    if top == "proof":
        return "cache_proofs"
    if top == "summary":
        return "cache_summaries"
    if top == "stdlib":
        return "cache_stdlib"
    if top == "runtime":
        return "cache_runtime"
    if top in ("ppx", "ppx-entry", "ppx-ast"):
        return "cache_ppx"
    if top in ("occ-unit", "occ-obj", "occ-c"):
        return "cache_occ"
    if top == "stat-index":
        return "cache_index"
    return "cache_other"


def scan_root(root, classify):
    entries = defaultdict(lambda: {"files": 0, "inodes": {}})
    total_files = 0
    total_inodes = {}
    if not root.exists():
        return entries, total_files, total_inodes
    for dirpath, _dirnames, filenames in os.walk(root, followlinks=False):
        dp = Path(dirpath)
        rel_dir = () if dp == root else dp.relative_to(root).parts
        for name in filenames:
            p = dp / name
            try:
                st = os.lstat(p)
            except OSError:
                continue
            if not os.path.stat.S_ISREG(st.st_mode):
                continue
            cat = classify(rel_dir + (name,))
            key = (st.st_dev, st.st_ino)
            alloc = getattr(st, "st_blocks", 0) * 512 if hasattr(st, "st_blocks") else st.st_size
            info = (str(p), st.st_size, alloc)
            entries[cat]["files"] += 1
            entries[cat]["inodes"].setdefault(key, info)
            total_files += 1
            total_inodes.setdefault(key, info)
    return entries, total_files, total_inodes


def sha256_file(path, memo, key):
    if key in memo:
        return memo[key]
    h = hashlib.sha256()
    with open(path, "rb") as f:
        while chunk := f.read(65536):
            h.update(chunk)
    digest = h.hexdigest()
    memo[key] = digest
    return digest


def summarize(files, inodes, hash_memo):
    logical = sum(sz for _, sz, _ in inodes.values())
    allocated = sum(al for _, _, al in inodes.values())
    by_size = defaultdict(list)
    for key, (path, sz, _) in inodes.items():
        if sz > 0:
            by_size[sz].append((key, path))
    dup = 0
    for sz, items in by_size.items():
        if len(items) < 2:
            continue
        counts = defaultdict(int)
        for key, path in items:
            try:
                counts[sha256_file(path, hash_memo, key)] += 1
            except OSError:
                pass
        for count in counts.values():
            if count > 1:
                dup += (count - 1) * sz
    return {
        "files": files,
        "unique_inodes": len(inodes),
        "logical_bytes": logical,
        "allocated_bytes": allocated,
        "duplicate_content_bytes": dup,
    }


def fmt_bytes(n):
    for unit, div in (("GiB", 1 << 30), ("MiB", 1 << 20), ("KiB", 1 << 10)):
        if n >= div:
            return f"{n / div:.1f} {unit}"
    return f"{n} B"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--json", action="store_true")
    parser.add_argument("--build-dir", type=Path, default=Path("build"))
    parser.add_argument("--cache-dir", type=Path, default=resolve_cache_dir())
    args = parser.parse_args()

    build_cats, b_files, b_inodes = scan_root(args.build_dir, classify_build)
    cache_cats, c_files, c_inodes = scan_root(args.cache_dir, classify_cache)
    overall_inodes = dict(b_inodes)
    overall_inodes.update(c_inodes)

    hash_memo = {}
    order_build = [
        "build_host/test", "build_host/lib", "build_host/bin",
        "build_rt", "build_asan", "build_tsan", "build_stdlib",
        "build_qbe", "build_examples", "build_bootstrap", "build_other",
    ]
    order_cache = [
        "cache_archives", "cache_packages", "cache_units", "cache_proofs",
        "cache_stdlib", "cache_runtime", "cache_ppx", "cache_occ",
        "cache_index", "cache_other",
    ]
    rows = []
    for k in order_build:
        v = build_cats[k]
        rows.append({"id": k, "scope": "build", **summarize(v["files"], v["inodes"], hash_memo)})
    for k in order_cache:
        v = cache_cats[k]
        rows.append({"id": k, "scope": "shared_cache", **summarize(v["files"], v["inodes"], hash_memo)})

    report = {
        "build_dir": str(args.build_dir),
        "cache_dir": str(args.cache_dir),
        "shared_extents": None,
        "shared_extents_note": "unknown: filesystem extent sharing not queried",
        "categories": rows,
        "build_totals": summarize(b_files, b_inodes, hash_memo),
        "cache_totals": summarize(c_files, c_inodes, hash_memo),
        "overall": summarize(b_files + c_files, overall_inodes, hash_memo),
    }
    if args.json:
        print(json.dumps(report, indent=2))
        return
    print(f"Build dir: {args.build_dir}")
    print(f"Shared cache: {args.cache_dir}")
    print("Shared extents: unknown (filesystem extent sharing not queried)\n")
    print(f"{'Category':22s} {'Files':>8s} {'Inodes':>8s} {'Logical':>12s} {'Allocated':>12s} {'Duplicates':>12s}")
    for r in rows:
        print(f"{r['id']:22s} {r['files']:8d} {r['unique_inodes']:8d} "
              f"{fmt_bytes(r['logical_bytes']):>12s} {fmt_bytes(r['allocated_bytes']):>12s} "
              f"{fmt_bytes(r['duplicate_content_bytes']):>12s}")
    print()
    for label, key in (("Build total", "build_totals"), ("Cache total", "cache_totals"), ("Overall", "overall")):
        t = report[key]
        print(f"{label:22s} {t['files']:8d} {t['unique_inodes']:8d} "
              f"{fmt_bytes(t['logical_bytes']):>12s} {fmt_bytes(t['allocated_bytes']):>12s} "
              f"{fmt_bytes(t['duplicate_content_bytes']):>12s}")


if __name__ == "__main__":
    main()
