#!/usr/bin/env python3
"""Generate an incremental contract coverage report from a package snapshot."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import sys


FIRST_PARTY_PORTS = {
    "alcotest-stubs",
    "arc-lwt-unix",
    "arc-threads",
    "arc-unix",
    "bisect-common",
    "bisect-report",
    "bisect-runtime",
    "bisect_ppx",
    "cdp",
    "console",
    "console-input",
    "console-text",
    "console-width",
    "crunch-unix",
    "dispatch",
    "jsonkit",
    "jsonkit-jsonschema",
    "jsonkit-ppx",
    "matrix",
    "mosaic_ui",
    "nghttp2",
    "testcontainers",
    "testcontainers-postgres",
    "webs-http2",
    "webs-http3",
}

VAL_DECL_RE = re.compile(r"^\s*val\s+([a-z_][A-Za-z0-9_']*|[(][^)]+[)])\s*:", re.MULTILINE)
CONTRACT_RE = re.compile(r"\(\*@\s*([A-Za-z_][A-Za-z0-9_']*)\s*=\s*([^\s*]+)(.*?)\*\)", re.DOTALL)


def unquote(token):
    if token.startswith('"') and token.endswith('"') and len(token) >= 2:
        return bytes(token[1:-1], "utf-8").decode("unicode_escape")
    return token


def tokenize(line):
    tokens = []
    i, n = 0, len(line)
    while i < n:
        ch = line[i]
        if ch in " \t\r":
            i += 1
        elif ch == "#":
            break
        elif ch == '"':
            j = i + 1
            while j < n:
                if line[j] == "\\":
                    j += 2
                elif line[j] == '"':
                    j += 1
                    break
                else:
                    j += 1
            tokens.append(unquote(line[i:j]))
            i = j
        else:
            j = i
            while j < n and line[j] not in " \t\r#":
                j += 1
            tokens.append(line[i:j])
            i = j
    return tokens


def parse_snapshot(text):
    recipes = []
    cur = None
    for raw in text.splitlines():
        toks = tokenize(raw)
        if not toks or toks == ["schema", "1"]:
            continue
        if toks[0] == "pkg":
            if cur is not None:
                recipes.append(cur)
            cur = {
                "name": toks[1],
                "version": toks[2],
                "deps": [],
                "local": None,
                "url": None,
                "sha256": None,
                "root": None,
                "tree": None,
                "wrapped": "false",
                "executable": None,
                "ppx": False,
                "preprocess": [],
                "license": None,
                "c_port": [],
                "exports": [],
                "files": [],
            }
        elif cur is not None:
            key = toks[0]
            if key == "dep":
                cur["deps"].append(toks[1])
            elif key == "local":
                cur["local"] = toks[1]
            elif key == "url":
                cur["url"] = toks[1]
            elif key == "sha256":
                cur["sha256"] = toks[1]
            elif key == "root":
                cur["root"] = toks[1]
            elif key == "tree":
                cur["tree"] = toks[1]
            elif key == "wrapped":
                cur["wrapped"] = toks[1]
            elif key == "executable":
                cur["executable"] = toks[1]
            elif key == "ppx":
                cur["ppx"] = toks[1] == "true"
            elif key == "preprocess":
                cur["preprocess"].append(toks[1:])
            elif key == "license":
                cur["license"] = toks[1]
            elif key in ("cflag", "ldflag", "c_include", "pkg_config"):
                cur["c_port"].append(toks)
            elif key == "export":
                cur["exports"].append(toks[1])
            elif key == "file" and len(toks) == 4 and toks[2] == "<=":
                cur["files"].append((toks[1], toks[3]))
    if cur is not None:
        recipes.append(cur)
    return recipes


def parse_contract_index(path):
    entries = {}
    if not path.is_file():
        return entries
    for raw in path.read_text().splitlines():
        toks = tokenize(raw)
        if not toks or toks == ["schema", "1"]:
            continue
        if toks[0] == "pack" and len(toks) == 8:
            _, name, version, src_digest, schema, rev, rel_path, pack_digest = toks
            entries[(name, version)] = {
                "source_digest": src_digest,
                "schema": int(schema),
                "revision": rev,
                "path": rel_path,
                "digest": pack_digest,
            }
    return entries


def extract_contracts(path):
    text = path.read_text()
    contracts = []
    for m in CONTRACT_RE.finditer(text):
        contracts.append(m.group(2))
    val_count = len(VAL_DECL_RE.findall(text))
    return val_count, contracts


def ownership(recipe):
    if recipe["local"] is not None:
        if recipe["name"] in FIRST_PARTY_PORTS:
            return "first-party"
        return "vendored-third-party"
    return "archive"


def role(recipe):
    if recipe["ppx"]:
        return "ppx"
    if recipe["executable"] is not None:
        return "executable"
    return "library"


def analyze(snapshot_path, index_path):
    pkg_root = snapshot_path.parent.parent
    recipes = parse_snapshot(snapshot_path.read_text())
    packs = parse_contract_index(index_path)

    rows = []
    for r in recipes:
        ml_files = [dst for dst, _ in r["files"] if dst.endswith(".ml")]
        mli_files = [(dst, src) for dst, src in r["files"] if dst.endswith(".mli")]
        inline_symbols = []
        exported_values = 0
        if r["local"] is not None:
            local_dir = pkg_root / r["local"]
            for dst, src in mli_files:
                f = local_dir / src
                if f.is_file():
                    vals, syms = extract_contracts(f)
                    exported_values += vals
                    stem = Path(dst).stem
                    unit = stem[:1].upper() + stem[1:]
                    for sym in syms:
                        inline_symbols.append(f"{unit}.{sym}")

        pack_entry = packs.get((r["name"], r["version"]))
        sidecar_symbols = []
        if pack_entry is not None:
            pack_dir = pkg_root / pack_entry["path"]
            if pack_dir.is_dir():
                for mlc in sorted(pack_dir.glob("*.mlc")):
                    _, syms = extract_contracts(mlc)
                    unit = mlc.stem[:1].upper() + mlc.stem[1:]
                    for sym in syms:
                        sidecar_symbols.append(f"{unit}.{sym}")

        rows.append(
            {
                "name": r["name"],
                "version": r["version"],
                "ownership": ownership(r),
                "role": role(r),
                "ml_count": len(ml_files),
                "mli_count": len(mli_files),
                "missing_interfaces": len(mli_files) == 0,
                "exported_values": exported_values if r["local"] is not None else None,
                "inline_clauses": len(inline_symbols),
                "inline_symbols": inline_symbols,
                "sidecar_pack": pack_entry["revision"] if pack_entry else None,
                "sidecar_clauses": len(sidecar_symbols),
                "sidecar_symbols": sidecar_symbols,
                "total_clauses": len(inline_symbols) + len(sidecar_symbols),
            }
        )

    summary = {
        "total_recipes": len(rows),
        "first_party_count": sum(1 for r in rows if r["ownership"] == "first-party"),
        "vendored_third_party_count": sum(
            1 for r in rows if r["ownership"] == "vendored-third-party"
        ),
        "archive_count": sum(1 for r in rows if r["ownership"] == "archive"),
        "ppx_count": sum(1 for r in rows if r["role"] == "ppx"),
        "library_count": sum(1 for r in rows if r["role"] == "library"),
        "executable_count": sum(1 for r in rows if r["role"] == "executable"),
        "missing_interface_packages": [
            r["name"] for r in rows if r["missing_interfaces"]
        ],
        "covered_packages": [r["name"] for r in rows if r["total_clauses"] > 0],
        "inline_clause_total": sum(r["inline_clauses"] for r in rows),
        "sidecar_clause_total": sum(r["sidecar_clauses"] for r in rows),
    }
    return {"summary": summary, "packages": rows}


def render_text(report):
    s = report["summary"]
    lines = [
        f"Catalog recipes: {s['total_recipes']} "
        f"(first-party={s['first_party_count']}, "
        f"vendored-third-party={s['vendored_third_party_count']}, "
        f"archive={s['archive_count']})",
        f"Roles: libraries={s['library_count']}, ppx={s['ppx_count']}, executables={s['executable_count']}",
        f"Missing .mli interfaces ({len(s['missing_interface_packages'])}): "
        + ", ".join(s["missing_interface_packages"]),
        f"Covered packages ({len(s['covered_packages'])}): "
        f"inline={s['inline_clause_total']}, sidecar={s['sidecar_clause_total']}",
        "",
        f"{'PACKAGE':28s} {'OWNERSHIP':20s} {'ROLE':10s} {'ML/MLI':7s} {'VALS':5s} {'INLINE':6s} {'SIDECAR':7s}",
    ]
    for r in report["packages"]:
        vals = "-" if r["exported_values"] is None else str(r["exported_values"])
        lines.append(
            f"{r['name']:28s} {r['ownership']:20s} {r['role']:10s} "
            f"{r['ml_count']:2d}/{r['mli_count']:<4d} {vals:5s} "
            f"{r['inline_clauses']:6d} {r['sidecar_clauses']:7d}"
        )
    return "\n".join(lines)


def main():
    parser = argparse.ArgumentParser(description="Report snapshot contract coverage.")
    parser.add_argument(
        "--snapshot",
        type=Path,
        default=Path("packages/snapshots/default.snap"),
        help="Snapshot path",
    )
    parser.add_argument(
        "--contracts-index",
        type=Path,
        default=Path("packages/contracts/index"),
        help="Contract pack index path",
    )
    parser.add_argument("--json", action="store_true", help="Emit JSON report")
    args = parser.parse_args()
    report = analyze(args.snapshot.resolve(), args.contracts_index.resolve())
    if args.json:
        print(json.dumps(report, indent=2))
    else:
        print(render_text(report))


if __name__ == "__main__":
    main()
