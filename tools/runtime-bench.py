#!/usr/bin/env python3
"""Build and compare pinned upstream workloads with the two native compilers."""
import argparse
import csv
import fcntl
import hashlib
import json
import platform
import resource
import statistics
import subprocess
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
BUILD = ROOT / "build/runtime-bench"
OCC = ROOT / "build/bin/occ"


def run(*args, cwd=ROOT, timeout=180):
    return subprocess.check_output(args, cwd=cwd, timeout=timeout)


def preflight():
    deadline = time.monotonic() + 1800
    while True:
        check = subprocess.run(["pgrep", "-x",
            "occ|ocpkg|ninja|ocamlopt|ocamlopt.opt|ocamlc|ocamlc.opt|llmopt|bench-occ|bench-stock"],
            stdout=subprocess.DEVNULL, timeout=5)
        if check.returncode == 1:
            return
        check.check_returncode()
        if time.monotonic() >= deadline:
            raise RuntimeError("another compiler or benchmark is active")
        time.sleep(2)


def source(repo, rev, paths):
    cache = BUILD / repo
    if not (cache / "HEAD").exists():
        run("git", "init", "--quiet", "--bare", cache)
    if subprocess.call(["git", "cat-file", "-e", rev], cwd=cache, timeout=10):
        run("git", "fetch", "--depth=1", "--no-tags",
            f"https://github.com/{repo}.git", rev, cwd=cache)
    return [run("git", "show", f"{rev}:{path}", cwd=cache) for path in paths]


def sandmark():
    rev = "5605805954a00497ed197c930641cddd580e1507"
    path = "benchmarks/benchmarksgame/spectralnorm2.ml"
    ml, config = source("ocaml-bench/sandmark", rev, [path, "run_config.json"])
    case = next(b for b in json.loads(config)["benchmarks"] if b["name"] == "spectralnorm2")
    return rev, {"spectralnorm2.ml": ml}, [case["runs"][0]["params"]]


def js_of_ocaml():
    rev = "ad17201d3ee52404b616871a7842aea6218155bd"
    ml, = source("ocsigen/js_of_ocaml", rev, ["benchmarks/sources/ml/quicksort.ml"])
    # Both sorts validate order and multiplicities internally, then exit silently.
    return rev, {"quicksort.ml": ml + b'\nlet () = print_int !seed;; print_newline ()\n'}, []


def domainslib():
    rev = "2a884868ff69c13ecef8efecca9ba1102ff11a7f"
    ml, = source("ocaml-multicore/domainslib", rev, ["test/fib.ml"])
    return rev, {"fib.ml": ml}, ["42"]


def batteries():
    rev = "f947f6627462e8935522e987befd42eec6ba19ba"
    ml, = source("ocaml-batteries-team/batteries-included", rev, ["benchsuite/bench_kahan.ml"])
    # Keep both array Kahan variants and their setup. Supply one fixed work
    # count instead of calibrating time separately with Batteries' Bench.
    start = ml.index(b"let array_kahan ")
    kernels = ml[start:ml.index(b"let list_fsum", start)]
    start = ml.index(b"let array = Array.make")
    setup = ml[start:ml.index(b"let list =", start)]
    main = b"""
let () =
  %s
  let n = int_of_string Sys.argv.(1) in
  let run f =
    let total = ref 0. in
    for _i = 1 to n do total := !total +. f array done;
    Printf.printf "%%.17g\\n" !total
  in
  run array_kahan;
  run array_kahan_opt
""" % setup
    return rev, {"bench_kahan.ml": kernels + main}, ["128"]


def containers():
    rev = "89c581be0fbc719d33f65cedf3f6c5794e098093"
    char, string, bench = source("c-cube/ocaml-containers", rev,
        ["src/core/CCChar.ml", "src/core/CCString.ml", "benchs/run_benchs.ml"])
    # The unrelated hash binding depends on GC-specific external C stubs.
    start = string.index(b"let hash (s : string)")
    string = string[:start] + string[string.index(b"let length =", start):]
    start = bench.index(b"let bench_find_special ~size n =")
    setup = bench[start:bench.index(b"    pp_pb", start)]

    def line(fragment):
        return next(s for s in bench[start:].splitlines() if fragment in s)

    case = b"\n".join([setup, line(b"let cur ="), line(b"and mk_cur").replace(b"and ", b"let ", 1),
                       line(b"assert (mk_cur"), line(b"let with_match ="), line(b"let expected =")])
    main = case + b"""
    assert (expected = n);
    let total = ref 0 in
    for _i = 1 to int_of_string Sys.argv.(1) do total := !total + mk_cur () done;
    Printf.printf "%d %d\\n" expected !total

let () =
  List.iter (fun size -> List.iter (bench_find_special ~size) [200_000; 1_000_000])
    [100; 1000]
"""
    return rev, {"CCChar.ml": char, "CCString.ml": string, "bench_find.ml": main}, ["128"]


CASES = {"sandmark": sandmark, "js_of_ocaml": js_of_ocaml,
         "domainslib": domainslib, "batteries": batteries, "containers": containers}


def sha(data):
    return hashlib.sha256(data).hexdigest()


def cpu():
    usage = resource.getrusage(resource.RUSAGE_CHILDREN)
    return usage.ru_utime + usage.ru_stime


def compare(name, pairs):
    rev, sources, args = CASES[name]()
    out = BUILD / name / str(time.time_ns())
    out.mkdir(parents=True)
    print(out, flush=True)
    preflight()
    commands = {"stock": ["ocamlopt", "-O3"],
                "occ": [str(OCC), "build", "--release", "--single-thread-rc"]}
    record = dict(project=name, revision=rev, machine=platform.platform(),
                  ocaml=run("ocamlopt", "-version").decode().strip(),
                  compiler=run("git", "rev-parse", "HEAD").decode().strip(),
                  occ_sha256=sha(OCC.read_bytes()), commands=commands, args=args,
                  source_sha256={k: sha(v) for k, v in sources.items()}, runs=[])
    for key, cmd in commands.items():
        work = out / key
        work.mkdir()
        for file, contents in sources.items():
            (work / file).write_bytes(contents)
        cmd.extend([*sources, "-o", "../bench-" + key])
        preflight()
        run(*cmd, cwd=work)
        if sha(OCC.read_bytes()) != record["occ_sha256"]:
            raise RuntimeError("compiler changed during the build")
    expected = None
    for i in range(pairs + 1):
        pair = {}
        for key in (list(commands) if i % 2 == 0 else reversed(commands)):
            preflight()
            before = cpu()
            start = time.perf_counter()
            data = run("./bench-" + key, *args, cwd=out)
            pair[key] = dict(wall=time.perf_counter() - start, cpu=cpu() - before)
            if not data:
                raise ValueError("benchmark produced no checkable output")
            if expected is None:
                expected = data
                record["output_sha256"] = sha(data)
                (out / "output").write_bytes(data)
            if data != expected:
                (out / "mismatch").write_bytes(data)
                raise ValueError(f"output mismatch in {key}, pair {i}")
        print(i, pair, flush=True)
        if i:
            record["runs"].append(pair)
        else:
            record["warmup"] = pair
        (out / "results.json").write_text(json.dumps(record, indent=2) + "\n")
    return record


def report(record):
    for metric in ("wall", "cpu"):
        stock, occ = (statistics.median(p[k][metric] for p in record["runs"]) for k in ("stock", "occ"))
        print(f"{metric} median stock {stock:.6f} s, occ {occ:.6f} s, {100*(occ/stock-1):+.2f}%")


def write_samples(records):
    path = BUILD / f"samples-{time.time_ns()}.csv"
    with path.open("w", newline="") as f:
        writer = csv.writer(f, lineterminator="\n")
        writer.writerow(["project", "pair", "first", "stock_wall_s", "occ_wall_s",
                         "stock_cpu_s", "occ_cpu_s", "stdout_sha256"])
        for record in records:
            for i, pair in enumerate([record["warmup"], *record["runs"]]):
                times = [f"{pair[k][metric]:.9f}" for metric in ("wall", "cpu")
                         for k in ("stock", "occ")]
                writer.writerow([record["project"], i, next(iter(pair)), *times, record["output_sha256"]])
    print(path)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("project", choices=[*CASES, "all"])
    parser.add_argument("--pairs", type=int, default=7)
    options = parser.parse_args()
    if options.pairs < 1:
        parser.error("expected at least one measured pair")
    BUILD.mkdir(exist_ok=True, parents=True)
    with (BUILD / "lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        records = []
        for name in CASES if options.project == "all" else [options.project]:
            record = compare(name, options.pairs)
            if records and record["occ_sha256"] != records[0]["occ_sha256"]:
                raise RuntimeError("compiler changed between projects")
            report(record)
            records.append(record)
        write_samples(records)
