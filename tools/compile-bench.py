#!/usr/bin/env python3
"""Measure clean, cached-repeat, and cache-disabled compilation timings."""
import argparse
import csv
import fcntl
import hashlib
import importlib.util
import os
import resource
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
BUILD = ROOT / "build/runtime-bench"
OCC = ROOT / "build/bin/occ"


def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def sha(data):
    return hashlib.sha256(data).hexdigest()


def time_cmd(cmd, cwd):
    r0 = resource.getrusage(resource.RUSAGE_CHILDREN)
    t0 = time.perf_counter()
    res = subprocess.run(cmd, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=True)
    wall = time.perf_counter() - t0
    r1 = resource.getrusage(resource.RUSAGE_CHILDREN)
    user = r1.ru_utime - r0.ru_utime
    sys_t = r1.ru_stime - r0.ru_stime
    return dict(
        wall_s=wall,
        user_s=user,
        sys_s=sys_t,
        cpu_s=user + sys_t,
        loadavg_1m=os.getloadavg()[0],
        stderr=res.stderr.decode(errors="replace"),
    )


def prepare_workload(name, work_root, rb, cm):
    if name == "25modules":
        proj = work_root / "pkg"
        cm.make_package(proj, unit_count=24, functions=96)
        files = {p.name: p.read_bytes() for p in sorted((proj / "src").glob("*.ml*"))}
        # Order interfaces before implementations matching Dep_graph/ocamlopt.
        ordered = sorted(files, key=lambda n: (int(n.startswith("main.")), n[:-4] if n.endswith(".mli") else n[:-3], 0 if n.endswith(".mli") else 1))
        expected = (proj / "expected.txt").read_bytes()
        return {k: files[k] for k in ordered}, [], expected
    rev, sources, args = rb.CASES[name]()
    return sources, args, None


def run_pair(name, pair_idx, sources, args, expected_bytes, rb, occ_hash):
    rows = []
    with tempfile.TemporaryDirectory(prefix=f"compile-bench-{name}-") as tmp:
        tmp = Path(tmp)
        order = ("stock", "occ") if pair_idx % 2 == 0 else ("occ", "stock")
        outputs = {}
        for comp in order:
            src_dir = tmp / comp / "src"
            src_dir.mkdir(parents=True)
            for fname, content in sources.items():
                (src_dir / fname).write_bytes(content)
            names = list(sources)
            if comp == "stock":
                for mode in ("clean", "repeat"):
                    rb.preflight()
                    exe = tmp / comp / f"bench-{mode}"
                    m = time_cmd(["ocamlopt", "-O3", *names, "-o", str(exe)], cwd=src_dir)
                    rows.append((name, mode, pair_idx, "stock", m))
                    if mode == "clean":
                        outputs["stock"] = subprocess.check_output([str(exe), *args], cwd=src_dir, timeout=60)
            else:
                cache = tmp / comp / "cache"
                for mode, extra in (
                    ("clean", ["--cache-dir", str(cache), "-v"]),
                    ("repeat", ["--cache-dir", str(cache), "-v"]),
                    ("bypass", ["--no-cache"]),
                ):
                    rb.preflight()
                    exe = tmp / comp / f"bench-{mode}"
                    m = time_cmd(
                        [str(OCC), "build", "--release", "--single-thread-rc", *extra, *names, "-o", str(exe)],
                        cwd=src_dir,
                    )
                    if sha(OCC.read_bytes()) != occ_hash:
                        raise RuntimeError("occ binary changed during benchmark")
                    if mode == "repeat" and "0 compiled," not in m["stderr"]:
                        raise RuntimeError(f"expected full cache hit on repeat for {name}, got: {m['stderr']}")
                    rows.append((name, mode, pair_idx, "occ", m))
                    if mode == "clean":
                        outputs["occ"] = subprocess.check_output([str(exe), *args], cwd=src_dir, timeout=60)
        if outputs["stock"] != outputs["occ"]:
            raise RuntimeError(f"output mismatch on {name} pair {pair_idx}")
        if expected_bytes is not None and outputs["occ"] != expected_bytes:
            raise RuntimeError(f"expected output mismatch on {name} pair {pair_idx}")
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--pairs", type=int, default=4)
    parser.add_argument("--output", type=Path, default=ROOT / "docs/compile-samples-cache-opt.csv")
    parser.add_argument(
        "--workloads",
        nargs="+",
        default=["domainslib", "js_of_ocaml", "batteries", "sandmark", "containers", "25modules"],
    )
    args = parser.parse_args()

    rb = load_module("rb", ROOT / "tools/runtime-bench.py")
    cm = load_module("cm", ROOT / "tools/compile-memory.py")
    BUILD.mkdir(parents=True, exist_ok=True)
    occ_hash = sha(OCC.read_bytes())

    all_rows = []
    with (BUILD / "lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        for name in args.workloads:
            with tempfile.TemporaryDirectory(prefix=f"prep-{name}-") as prep_dir:
                sources, run_args, expected = prepare_workload(name, Path(prep_dir), rb, cm)
            workload_rows = []
            for pair_idx in range(args.pairs + 1):
                rows = run_pair(name, pair_idx, sources, run_args, expected, rb, occ_hash)
                workload_rows.extend(rows)
                all_rows.extend(rows)
            measured = [r for r in workload_rows if r[2] > 0]
            print(f"=== {name} (pairs=1..{args.pairs}) ===", flush=True)
            for comp, modes in (("stock", ("clean", "repeat")), ("occ", ("clean", "repeat", "bypass"))):
                for mode in modes:
                    subset = [r[4] for r in measured if r[3] == comp and r[1] == mode]
                    w_med = statistics.median(m["wall_s"] for m in subset)
                    c_med = statistics.median(m["cpu_s"] for m in subset)
                    l_med = statistics.median(m["loadavg_1m"] for m in subset)
                    print(f"  {comp:5s} {mode:7s}: wall={w_med:.3f}s cpu={c_med:.3f}s load1={l_med:.2f}", flush=True)

    args.output.parent.mkdir(parents=True, exist_ok=True)
    with args.output.open("w", newline="") as f:
        writer = csv.writer(f, lineterminator="\n")
        writer.writerow(["workload", "mode", "pair", "compiler", "wall_s", "user_s", "sys_s", "cpu_s", "loadavg_1m"])
        for name, mode, pair_idx, comp, m in all_rows:
            writer.writerow([
                name, mode, pair_idx, comp,
                f"{m['wall_s']:.9f}", f"{m['user_s']:.9f}", f"{m['sys_s']:.9f}", f"{m['cpu_s']:.9f}",
                f"{m['loadavg_1m']:.2f}",
            ])
    print(f"Wrote {args.output}", flush=True)


if __name__ == "__main__":
    main()
