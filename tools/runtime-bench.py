#!/usr/bin/env python3
"""Compare pinned workloads with stock OCaml, OCamlCC and an optional prior build."""
import argparse
import csv
import fcntl
import hashlib
import itertools
import json
import os
import platform
import shutil
import signal
import statistics
import subprocess
import tarfile
import tempfile
import time
import urllib.request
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
            "llmopt|bench-occ|bench-stock|bench-baseline"],
            stdout=subprocess.DEVNULL, timeout=5)
        if check.returncode == 1:
            return
        check.check_returncode()
        if time.monotonic() >= deadline:
            raise RuntimeError("another benchmark is active")
        time.sleep(2)


def source(repo, rev, paths):
    cache = BUILD / repo
    if not (cache / "HEAD").exists():
        run("git", "init", "--quiet", "--bare", cache)
    if subprocess.call(["git", "cat-file", "-e", rev], cwd=cache, timeout=10):
        run("git", "fetch", "--depth=1", "--no-tags",
            f"https://github.com/{repo}.git", rev, cwd=cache)
    return [run("git", "show", f"{rev}:{path}", cwd=cache) for path in paths]


def archive_file(url, digest):
    cache = BUILD / "archives"
    cache.mkdir(parents=True, exist_ok=True)
    dst = cache / digest
    if dst.exists():
        if sha(dst.read_bytes()) == digest:
            return dst
        dst.unlink()
    ocpkg = Path.home() / ".cache/ocpkg/archives" / digest
    if ocpkg.exists():
        data = ocpkg.read_bytes()
        if sha(data) == digest:
            dst.write_bytes(data)
            return dst
    data = urllib.request.urlopen(url, timeout=60).read()
    if sha(data) != digest:
        raise RuntimeError(f"SHA-256 mismatch for {url}")
    dst.write_bytes(data)
    return dst


def extract_tar_files(archive_path, root_prefix, mappings):
    out = {}
    with tarfile.open(archive_path, "r:*") as tf:
        for dst_name, rel_path in mappings:
            member = tf.extractfile(f"{root_prefix}/{rel_path}")
            if member is None:
                raise RuntimeError(f"missing {root_prefix}/{rel_path} in {archive_path}")
            out[dst_name] = member.read()
    return out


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


def binarytrees():
    rev = "5605805954a00497ed197c930641cddd580e1507"
    ml, = source("ocaml-bench/sandmark", rev, ["benchmarks/benchmarksgame/binarytrees5.ml"])
    return rev, {"binarytrees5.ml": ml}, ["18"]


def map_bench():
    rev = "5605805954a00497ed197c930641cddd580e1507"
    ml, = source("ocaml-bench/sandmark", rev, ["benchmarks/stdlib/map_bench.ml"])
    # Keep the upstream IntMap definition, initial map, and operation kernels;
    # replace the CLI dispatch with a deterministic multi-operation checksum run.
    body = ml[:ml.index(b"let () =\n")]
    driver = b"""
let () =
  let n = int_of_string Sys.argv.(1) in
  let m1 = map_add (n * 1000) in
  let m2 = map_add_duplicate (n * 500) in
  let m3 = map_remove (n * 1000) in
  let c1 = IntMap.fold (fun k v acc -> acc + k + v) m1 0 in
  let c2 = IntMap.cardinal m2 + IntMap.cardinal m3 in
  let c3 = ref 0 in
  for _ = 1 to n do
    c3 := !c3 + IntMap.fold (fun k v acc -> acc + k + v) map 0;
    if IntMap.for_all (fun x y -> x < size && y < size) map then incr c3;
    (match IntMap.find_opt (size / 2) map with Some v -> c3 := !c3 + v | None -> ());
    let m4 = IntMap.map (fun a -> 2 * a) map in
    c3 := !c3 + (match IntMap.find_opt 42 m4 with Some v -> v | None -> 0)
  done;
  Printf.printf "%d %d %d\\n" c1 c2 !c3
"""
    return rev, {"map_bench.ml": body + driver}, ["300"]


def jsont_bench():
    bytesrw_sha = "d9cc6ff9940fb0d3732b1119b95961099d282b818012d899b1860abd0c478593"
    jsont_sha = "a90a5efaa8d01fa97596a16f94c6eecc8cf4d4b4b64e30e4262e88d233f71159"
    sandmark_rev = "5605805954a00497ed197c930641cddd580e1507"
    bytesrw_pkg = archive_file("https://erratique.ch/software/bytesrw/releases/bytesrw-0.1.0.tbz", bytesrw_sha)
    jsont_pkg = archive_file("https://github.com/dbuenzli/jsont/archive/refs/tags/v0.4.0.tar.gz", jsont_sha)
    sample_json, = source("ocaml-bench/sandmark", sandmark_rev, ["benchmarks/yojson/sample.json"])
    # Topological compilation order matching ocamldep -sort
    files = {}
    b_map = extract_tar_files(bytesrw_pkg, "bytesrw-0.1.0", [
        ("bytesrw.mli", "src/bytesrw.mli"),
        ("bytesrw_fmt.mli", "src/bytesrw_fmt.mli"),
        ("bytesrw_fmt.ml", "src/bytesrw_fmt.ml"),
        ("bytesrw_hex.mli", "src/bytesrw_hex.mli"),
        ("bytesrw_hex.ml", "src/bytesrw_hex.ml"),
        ("bytesrw_utf.mli", "src/bytesrw_utf.mli"),
        ("bytesrw.ml", "src/bytesrw.ml"),
        ("bytesrw_utf.ml", "src/bytesrw_utf.ml"),
    ])
    j_map = extract_tar_files(jsont_pkg, "jsont-0.4.0", [
        ("jsont_base.mli", "src/jsont_base.mli"),
        ("jsont_base.ml", "src/jsont_base.ml"),
        ("jsont.mli", "src/jsont.mli"),
        ("jsont.ml", "src/jsont.ml"),
        ("jsont_bytesrw.mli", "src/bytesrw/jsont_bytesrw.mli"),
        ("jsont_bytesrw.ml", "src/bytesrw/jsont_bytesrw.ml"),
    ])
    order = [
        "bytesrw.mli", "bytesrw_fmt.mli", "bytesrw_fmt.ml", "bytesrw_hex.mli", "bytesrw_hex.ml",
        "bytesrw_utf.mli", "jsont_base.mli", "jsont_base.ml", "jsont.mli", "jsont.ml",
        "jsont_bytesrw.mli", "bytesrw.ml", "bytesrw_utf.ml", "jsont_bytesrw.ml",
    ]
    all_src = {**b_map, **j_map}
    for name in order:
        files[name] = all_src[name]
    files["bench_jsont.ml"] = b"""
let rec count_json (nodes, keys, strs, nums) = function
  | Jsont.Null _ | Jsont.Bool _ -> (nodes + 1, keys, strs, nums)
  | Jsont.Number _ -> (nodes + 1, keys, strs, nums + 1)
  | Jsont.String _ -> (nodes + 1, keys, strs + 1, nums)
  | Jsont.Array (items, _) ->
      List.fold_left count_json (nodes + 1, keys, strs, nums) items
  | Jsont.Object (mems, _) ->
      List.fold_left
        (fun (n, k, s, f) (_name, v) -> count_json (n, k + 1, s, f) v)
        (nodes + 1, keys, strs, nums) mems

let () =
  let path = Sys.argv.(1) in
  let iters = int_of_string Sys.argv.(2) in
  let input = In_channel.with_open_bin path In_channel.input_all in
  let total_nodes = ref 0 in
  let total_keys = ref 0 in
  let total_strs = ref 0 in
  let total_nums = ref 0 in
  let total_out = ref 0 in
  for _ = 1 to iters do
    match Jsont_bytesrw.decode_string Jsont.json input with
    | Error err -> failwith err
    | Ok doc ->
        let n, k, s, f = count_json (0, 0, 0, 0) doc in
        total_nodes := !total_nodes + n;
        total_keys := !total_keys + k;
        total_strs := !total_strs + s;
        total_nums := !total_nums + f;
        (match Jsont_bytesrw.encode_string Jsont.json doc with
         | Error err -> failwith err
         | Ok encoded -> total_out := !total_out + String.length encoded)
  done;
  Printf.printf "%d %d %d %d %d\\n" !total_nodes !total_keys !total_strs !total_nums !total_out
"""
    return f"jsont-{jsont_sha[:12]}", files, ["sample.json", "80"], {"sample.json": sample_json}


def cmarkit_bench():
    cmarkit_sha = "d790b56985e9e4905751e6f529ab4f5e986cfe20475d2899dad80ef0555ffe37"
    pkg = archive_file("https://erratique.ch/software/cmarkit/releases/cmarkit-0.4.0.tbz", cmarkit_sha)
    files = extract_tar_files(pkg, "cmarkit-0.4.0", [
        ("cmarkit_data_html.ml", "src/cmarkit_data_html.ml"),
        ("cmarkit_data_uchar.ml", "src/cmarkit_data_uchar.ml"),
        ("cmarkit_data.mli", "src/cmarkit_data.mli"),
        ("cmarkit_data.ml", "src/cmarkit_data.ml"),
        ("cmarkit_base.mli", "src/cmarkit_base.mli"),
        ("cmarkit_base.ml", "src/cmarkit_base.ml"),
        ("cmarkit.mli", "src/cmarkit.mli"),
        ("cmarkit.ml", "src/cmarkit.ml"),
        ("cmarkit_renderer.mli", "src/cmarkit_renderer.mli"),
        ("cmarkit_renderer.ml", "src/cmarkit_renderer.ml"),
        ("cmarkit_commonmark.mli", "src/cmarkit_commonmark.mli"),
        ("cmarkit_commonmark.ml", "src/cmarkit_commonmark.ml"),
        ("cmarkit_html.mli", "src/cmarkit_html.mli"),
        ("cmarkit_html.ml", "src/cmarkit_html.ml"),
        ("cmarkit_latex.mli", "src/cmarkit_latex.mli"),
        ("cmarkit_latex.ml", "src/cmarkit_latex.ml"),
    ])
    docs = extract_tar_files(pkg, "cmarkit-0.4.0", [
        ("README.md", "README.md"),
        ("CHANGES.md", "CHANGES.md"),
        ("basic.exts.md", "test/expect/basic.exts.md"),
        ("bugs.exts.md", "test/expect/bugs.exts.md"),
    ])
    corpus = (docs["README.md"] + b"\n" + docs["CHANGES.md"] + b"\n"
              + docs["basic.exts.md"] + b"\n" + docs["bugs.exts.md"]) * 4
    files["bench_cmarkit.ml"] = b"""
let () =
  let path = Sys.argv.(1) in
  let iters = int_of_string Sys.argv.(2) in
  let md = In_channel.with_open_bin path In_channel.input_all in
  let total_len = ref 0 in
  let checksum = ref 0 in
  for _ = 1 to iters do
    let doc = Cmarkit.Doc.of_string ~strict:false md in
    let html = Cmarkit_html.of_doc ~safe:false doc in
    let len = String.length html in
    total_len := !total_len + len;
    if len > 0 then checksum := !checksum lxor Char.code html.[len / 2]
  done;
  Printf.printf "%d %d\\n" !total_len !checksum
"""
    return f"cmarkit-{cmarkit_sha[:12]}", files, ["corpus.md", "250"], {"corpus.md": corpus}


def lexifi_g2pp():
    rev = "5605805954a00497ed197c930641cddd580e1507"
    names = [
        "date.mli", "date.ml",
        "math.mli", "math.ml",
        "optimization.mli", "optimization.ml",
        "g2pp_calibration.mli", "g2pp_calibration.ml",
        "main.ml",
    ]
    contents = source("ocaml-bench/sandmark", rev, [f"benchmarks/lexifi-g2pp/{n}" for n in names])
    return rev, dict(zip(names, contents)), []


CORE_CASES = {
    "sandmark": sandmark,
    "js_of_ocaml": js_of_ocaml,
    "domainslib": domainslib,
    "batteries": batteries,
    "containers": containers,
}

BROAD_CASES = {
    "binarytrees": binarytrees,
    "map": map_bench,
    "jsont": jsont_bench,
    "cmarkit": cmarkit_bench,
    "lexifi_g2pp": lexifi_g2pp,
}

CASES = {**CORE_CASES, **BROAD_CASES}


def sha(data):
    return hashlib.sha256(data).hexdigest()


def measure(exe, args, cwd, timeout=180):
    # wait4 reports this child's peak RSS. RUSAGE_CHILDREN would include
    # the compiler and every earlier execution in this process.
    def expired(signum, frame):
        raise subprocess.TimeoutExpired([exe, *args], timeout)

    with tempfile.TemporaryFile() as output:
        start = time.perf_counter()
        with subprocess.Popen([exe, *args], cwd=cwd, stdout=output) as p:
            previous = signal.signal(signal.SIGALRM, expired)
            signal.alarm(timeout)
            try:
                _, status, usage = os.wait4(p.pid, 0)
                p.returncode = os.waitstatus_to_exitcode(status)
            except BaseException:
                p.kill()
                raise
            finally:
                signal.alarm(0)
                signal.signal(signal.SIGALRM, previous)
        wall = time.perf_counter() - start
        if p.returncode:
            raise subprocess.CalledProcessError(p.returncode, p.args)
        output.seek(0)
        return output.read(), dict(wall=wall, cpu=usage.ru_utime + usage.ru_stime,
                                   peak_rss_bytes=usage.ru_maxrss * (1 if platform.system() == "Darwin" else 1024),
                                   loadavg_1m=os.getloadavg()[0])


def run_order(i, three_way):
    if not three_way:
        return ("stock", "occ") if i % 2 == 0 else ("occ", "stock")
    orders = list(itertools.permutations(("stock", "baseline", "occ")))
    # Rotate the first binary every round and cover all orders in six rounds.
    return (orders[::2] + orders[1::2])[(i - 1) % 6]


def check_baseline(record, previous):
    for key in ("project", "revision", "args", "source_sha256"):
        if record[key] != previous[key]:
            raise ValueError(f"baseline {key} differs for {record['project']}")


def unpack_case(name):
    res = CASES[name]()
    if len(res) == 3:
        rev, sources, args = res
        return rev, sources, args, {}
    return res


def compare(name, pairs, baseline=None):
    rev, sources, args, data_files = unpack_case(name)
    out = BUILD / name / str(time.time_ns())
    out.mkdir(parents=True)
    for fname, content in data_files.items():
        (out / fname).write_bytes(content)
    print(out, flush=True)
    preflight()
    commands = {"stock": ["ocamlopt", "-O3"],
                "occ": [str(OCC), "build", "--release"]}
    record = dict(project=name, revision=rev, machine=platform.platform(),
                  ocaml=run("ocamlopt", "-version").decode().strip(),
                  compiler=run("git", "rev-parse", "HEAD").decode().strip(),
                  occ_sha256=sha(OCC.read_bytes()), commands=commands, args=args,
                  source_sha256={k: sha(v) for k, v in sources.items()},
                  data_sha256={k: sha(v) for k, v in data_files.items()}, runs=[])
    binaries = ["stock", "occ"]
    if baseline:
        previous = json.loads((baseline / "results.json").read_text())
        check_baseline(record, previous)
        if "data_sha256" in previous and previous["data_sha256"] != record["data_sha256"]:
            raise ValueError(f"baseline data differs for {name}")
        for fname, data in data_files.items():
            if data != (baseline / fname).read_bytes():
                raise ValueError(f"baseline input differs: {fname}")
        record["baseline"] = {k: previous[k] for k in ("compiler", "occ_sha256", "output_sha256")}
        shutil.copy2(baseline / "bench-occ", out / "bench-baseline")
        binaries.append("baseline")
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
    record["binary_sha256"] = {k: sha((out / ("bench-" + k)).read_bytes()) for k in binaries}
    if baseline and "binary_sha256" in previous:
        if previous["binary_sha256"]["occ"] != record["binary_sha256"]["baseline"]:
            raise ValueError("baseline binary changed")
    expected = None
    for i in range(pairs + 1):
        pair = {}
        for key in run_order(i, baseline is not None):
            preflight()
            data, pair[key] = measure("./bench-" + key, args, out)
            if not data:
                raise ValueError("benchmark produced no checkable output")
            if expected is None:
                expected = data
                record["output_sha256"] = sha(data)
                if baseline and record["output_sha256"] != previous["output_sha256"]:
                    raise ValueError("output differs from original baseline run")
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
        if "baseline" in record:
            baseline = statistics.median(p["baseline"][metric] for p in record["runs"])
            print(f"{metric} median baseline {baseline:.6f} s, occ change {100*(occ/baseline-1):+.2f}%")


def write_samples(records, csv_out=None):
    path = csv_out or (BUILD / f"samples-{time.time_ns()}.csv")
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as f:
        writer = csv.writer(f, lineterminator="\n")
        compilers = ["stock", "occ"]
        if "baseline" in records[0]:
            compilers.append("baseline")
        columns = [(k, metric, unit) for metric, unit in (
            ("wall", "wall_s"), ("cpu", "cpu_s"), ("loadavg_1m", "load1"), ("peak_rss_bytes", "peak_rss_bytes")
        ) for k in compilers]
        writer.writerow(["project", "pair", "first", *[f"{k}_{unit}" for k, _, unit in columns],
                         "order", "stdout_sha256"])
        for record in records:
            for i, pair in enumerate([record["warmup"], *record["runs"]]):
                values = [pair[k][metric] for k, metric, _ in columns]
                writer.writerow([record["project"], i, next(iter(pair)), *values,
                                 " ".join(pair), record["output_sha256"]])
    print(path)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("project", choices=[*CASES, "all"], nargs="+")
    parser.add_argument("--group", choices=["core", "broad", "all"], default="all")
    parser.add_argument("--pairs", type=int, default=7)
    parser.add_argument("--csv-out", type=Path)
    parser.add_argument("--baseline", type=Path, action="append", default=[], metavar="DIR",
                        help="also execute bench-occ from a trusted earlier run (one DIR per project)")
    options = parser.parse_args()
    if options.pairs < 1:
        parser.error("expected at least one measured pair")
    if options.project == ["all"]:
        if options.group == "core":
            selected = list(CORE_CASES)
        elif options.group == "broad":
            selected = list(BROAD_CASES)
        else:
            selected = list(CASES)
    else:
        if "all" in options.project:
            parser.error("'all' cannot be combined with individual project names")
        selected = options.project
    baselines = {}
    baseline_compiler = None
    for path in options.baseline:
        previous = json.loads((path / "results.json").read_text())
        name = previous["project"]
        if name in baselines or name not in selected:
            parser.error(f"duplicate or unselected baseline project: {name}")
        if baselines and baseline_compiler != previous["occ_sha256"]:
            parser.error("baseline projects use different compiler binaries")
        baseline_compiler = previous["occ_sha256"]
        baselines[name] = path
    if baselines and set(baselines) != set(selected):
        parser.error("supply one --baseline directory per selected project")
    BUILD.mkdir(exist_ok=True, parents=True)
    with (BUILD / "lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        records = []
        for name in selected:
            record = compare(name, options.pairs, baselines.get(name))
            if records and record["occ_sha256"] != records[0]["occ_sha256"]:
                raise RuntimeError("compiler changed between projects")
            report(record)
            records.append(record)
        write_samples(records, options.csv_out)
