#!/usr/bin/env python3
"""Investigate parallel scaling across Domainslib, raw Domain.spawn, and GC behavior."""
import argparse
import csv
import fcntl
import hashlib
import importlib.util
import json
import os
import resource
import statistics
import subprocess
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
BUILD = ROOT / "build/runtime-bench"
OCC = ROOT / "build/bin/occ"
DOMAINSLIB_PORT = ROOT / "packages/ports/domainslib"


def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def sha(data):
    return hashlib.sha256(data).hexdigest()


def run_timed(cmd, args, cwd):
    r0 = resource.getrusage(resource.RUSAGE_CHILDREN)
    t0 = time.perf_counter()
    data = subprocess.check_output([cmd, *args], cwd=cwd, timeout=180)
    wall = time.perf_counter() - t0
    r1 = resource.getrusage(resource.RUSAGE_CHILDREN)
    user = r1.ru_utime - r0.ru_utime
    sys_t = r1.ru_stime - r0.ru_stime
    return dict(
        data=data,
        wall_s=wall,
        user_s=user,
        sys_s=sys_t,
        cpu_s=user + sys_t,
        loadavg_1m=os.getloadavg()[0],
    )


RAW_DOMAIN_SPECTRALNORM = b"""
let num_domains = try int_of_string Sys.argv.(1) with _ -> 1
let n = try int_of_string Sys.argv.(2) with _ -> 2000

let eval_A i j = 1. /. float ((i + j) * (i + j + 1) / 2 + i + 1)

let parallel_range n f =
  if num_domains <= 1 then f 0 (n - 1)
  else begin
    let chunk = (n + num_domains - 1) / num_domains in
    let workers =
      Array.init (num_domains - 1) (fun d ->
        let s = d * chunk in
        let e = min (n - 1) (s + chunk - 1) in
        Domain.spawn (fun () -> if s <= e then f s e))
    in
    let s = (num_domains - 1) * chunk in
    if s <= n - 1 then f s (n - 1);
    Array.iter Domain.join workers
  end

let eval_A_times_u u v =
  let len = Array.length v in
  let last = len - 1 in
  parallel_range len (fun s e ->
    for i = s to e do
      let vi = ref 0. in
      for j = 0 to last do vi := !vi +. eval_A i j *. u.(j) done;
      v.(i) <- !vi
    done)

let eval_At_times_u u v =
  let len = Array.length v in
  let last = len - 1 in
  parallel_range len (fun s e ->
    for i = s to e do
      let vi = ref 0. in
      for j = 0 to last do vi := !vi +. eval_A j i *. u.(j) done;
      v.(i) <- !vi
    done)

let eval_AtA_times_u u v =
  let w = Array.make (Array.length u) 0.0 in
  eval_A_times_u u w;
  eval_At_times_u w v

let () =
  let u = Array.make n 1.0 and v = Array.make n 0.0 in
  for _i = 0 to 9 do
    eval_AtA_times_u u v;
    eval_AtA_times_u v u
  done;
  let vv = ref 0.0 and vBv = ref 0.0 in
  for i = 0 to n - 1 do
    vv := !vv +. v.(i) *. v.(i);
    vBv := !vBv +. u.(i) *. v.(i)
  done;
  Printf.printf "%0.9f\\n" (sqrt (!vBv /. !vv))
"""


PERSISTENT_POOL_SPECTRALNORM = b"""
let num_domains = try int_of_string Sys.argv.(1) with _ -> 1
let n = try int_of_string Sys.argv.(2) with _ -> 2000

let eval_A i j = 1. /. float ((i + j) * (i + j + 1) / 2 + i + 1)

type pool = {
  mutex : Mutex.t;
  cond_work : Condition.t;
  cond_done : Condition.t;
  mutable gen : int;
  mutable stop : bool;
  mutable pending : int;
  mutable task : int -> int -> int -> unit;
  mutable workers : unit Domain.t array;
}

let create_pool count =
  let mutex = Mutex.create () in
  let cond_work = Condition.create () in
  let cond_done = Condition.create () in
  let t = {
    mutex; cond_work; cond_done;
    gen = 0; stop = false; pending = 0;
    task = (fun _ _ _ -> ());
    workers = [||];
  } in
  let worker_fn id =
    let last_gen = ref 0 in
    let rec loop () =
      Mutex.lock t.mutex;
      while not t.stop && t.gen = !last_gen do
        Condition.wait t.cond_work t.mutex
      done;
      if t.stop then Mutex.unlock t.mutex
      else begin
        let g = t.gen in
        let fn = t.task in
        Mutex.unlock t.mutex;
        last_gen := g;
        fn id num_domains n;
        Mutex.lock t.mutex;
        t.pending <- t.pending - 1;
        if t.pending = 0 then Condition.signal t.cond_done;
        Mutex.unlock t.mutex;
        loop ()
      end
    in
    loop ()
  in
  t.workers <- Array.init (max 0 (count - 1)) (fun i -> Domain.spawn (fun () -> worker_fn i));
  t

let run_pool pool fn =
  if num_domains <= 1 then fn 0 1 n
  else begin
    Mutex.lock pool.mutex;
    pool.task <- fn;
    pool.pending <- num_domains - 1;
    pool.gen <- pool.gen + 1;
    Condition.broadcast pool.cond_work;
    Mutex.unlock pool.mutex;
    fn (num_domains - 1) num_domains n;
    Mutex.lock pool.mutex;
    while pool.pending > 0 do
      Condition.wait pool.cond_done pool.mutex
    done;
    Mutex.unlock pool.mutex
  end

let destroy_pool pool =
  Mutex.lock pool.mutex;
  pool.stop <- true;
  Condition.broadcast pool.cond_work;
  Mutex.unlock pool.mutex;
  Array.iter Domain.join pool.workers

let range_for id count len =
  let chunk = (len + count - 1) / count in
  let s = id * chunk in
  let e = min (len - 1) (s + chunk - 1) in
  (s, e)

let eval_A_times_u pool u v =
  let len = Array.length v in
  let last = len - 1 in
  run_pool pool (fun id count _ ->
    let s, e = range_for id count len in
    for i = s to e do
      let vi = ref 0. in
      for j = 0 to last do vi := !vi +. eval_A i j *. u.(j) done;
      v.(i) <- !vi
    done)

let eval_At_times_u pool u v =
  let len = Array.length v in
  let last = len - 1 in
  run_pool pool (fun id count _ ->
    let s, e = range_for id count len in
    for i = s to e do
      let vi = ref 0. in
      for j = 0 to last do vi := !vi +. eval_A j i *. u.(j) done;
      v.(i) <- !vi
    done)

let eval_AtA_times_u pool u v =
  let w = Array.make (Array.length u) 0.0 in
  eval_A_times_u pool u w;
  eval_At_times_u pool w v

let () =
  let pool = create_pool num_domains in
  let u = Array.make n 1.0 and v = Array.make n 0.0 in
  for _i = 0 to 9 do
    eval_AtA_times_u pool u v;
    eval_AtA_times_u pool v u
  done;
  destroy_pool pool;
  let vv = ref 0.0 and vBv = ref 0.0 in
  for i = 0 to n - 1 do
    vv := !vv +. v.(i) *. v.(i);
    vBv := !vBv +. u.(i) *. v.(i)
  done;
  Printf.printf "%0.9f\\n" (sqrt (!vBv /. !vv))
"""


RAW_DOMAIN_BINARYTREES = b"""
type 'a tree = Empty | Node of 'a tree * 'a tree

let rec make d =
  if d = 0 then Node (Empty, Empty)
  else let d = d - 1 in Node (make d, make d)

let rec check = function
  | Empty -> 0
  | Node (l, r) -> 1 + check l + check r

let num_domains = try int_of_string Sys.argv.(1) with _ -> 1
let max_depth =
  let n = try int_of_string Sys.argv.(2) with _ -> 17 in
  max 6 n
let min_depth = 4
let stretch_depth = max_depth + 1

let parallel_sum niter d =
  if num_domains <= 1 || niter < num_domains then begin
    let c = ref 0 in
    for _ = 1 to niter do c := !c + check (make d) done;
    !c
  end else begin
    let chunk = niter / num_domains in
    let rem = niter mod num_domains in
    let work count =
      let c = ref 0 in
      for _ = 1 to count do c := !c + check (make d) done;
      !c
    in
    let workers =
      Array.init (num_domains - 1) (fun idx ->
        let count = chunk + (if idx < rem then 1 else 0) in
        Domain.spawn (fun () -> work count))
    in
    let total = ref (work chunk) in
    Array.iter (fun dom -> total := !total + Domain.join dom) workers;
    !total
  end

let () =
  let c = check (make stretch_depth) in
  Printf.printf "stretch tree of depth %i\\t check: %i\\n" stretch_depth c;
  let long_lived_tree = make max_depth in
  for i = 0 to ((max_depth - min_depth) / 2 + 1) - 1 do
    let d = min_depth + i * 2 in
    let niter = 1 lsl (max_depth - d + min_depth) in
    let c = parallel_sum niter d in
    Printf.printf "%i\\t trees of depth %i\\t check: %i\\n" niter d c
  done;
  Printf.printf "long lived tree of depth %i\\t check: %i\\n" max_depth (check long_lived_tree)
"""


def build_domainslib_binaries(work, rb):
    rev = "2a884868ff69c13ecef8efecca9ba1102ff11a7f"
    ml, = rb.source("ocaml-multicore/domainslib", rev, ["test/spectralnorm2_multicore.ml"])
    stock_dir = work / "stock"
    stock_dir.mkdir()
    (stock_dir / "spectralnorm2_multicore.ml").write_bytes(ml)
    rb.preflight()
    subprocess.run(
        ["ocamlfind", "ocamlopt", "-O3", "-package", "domainslib", "-linkpkg",
         "spectralnorm2_multicore.ml", "-o", str(work / "bench-stock")],
        cwd=stock_dir, check=True,
    )
    occ_dir = work / "occ"
    occ_dir.mkdir()
    port_files = ["fun_queue.mli", "fun_queue.ml", "chan.mli", "chan.ml",
                  "task.mli", "task.ml", "domainslib.ml"]
    for pf in port_files:
        (occ_dir / pf).write_bytes((DOMAINSLIB_PORT / pf).read_bytes())
    (occ_dir / "spectralnorm2_multicore.ml").write_bytes(ml)
    rb.preflight()
    subprocess.run(
        [str(OCC), "build", "--release", "--no-cache", *port_files,
         "spectralnorm2_multicore.ml", "-o", str(work / "bench-occ")],
        cwd=occ_dir, check=True,
    )
    return work / "bench-stock", work / "bench-occ"


def build_plain_binaries(work, fname, src_bytes, rb):
    stock_dir = work / "stock"
    stock_dir.mkdir()
    (stock_dir / fname).write_bytes(src_bytes)
    rb.preflight()
    subprocess.run(["ocamlopt", "-O3", fname, "-o", str(work / "bench-stock")], cwd=stock_dir, check=True)
    occ_dir = work / "occ"
    occ_dir.mkdir()
    (occ_dir / fname).write_bytes(src_bytes)
    rb.preflight()
    subprocess.run([str(OCC), "build", "--release", "--no-cache", fname, "-o", str(work / "bench-occ")], cwd=occ_dir, check=True)
    return work / "bench-stock", work / "bench-occ"


def run_scaling(experiment, workload, work, stock_bin, occ_bin, extra_args, domain_counts, pairs, rb):
    rows = []
    expected = None
    for p in range(pairs + 1):
        rotated = domain_counts[p % len(domain_counts):] + domain_counts[:p % len(domain_counts)]
        for dom in rotated:
            comp_order = ("stock", "occ") if p % 2 == 0 else ("occ", "stock")
            for comp in comp_order:
                rb.preflight()
                exe = stock_bin if comp == "stock" else occ_bin
                m = run_timed(str(exe), [str(dom), *extra_args], cwd=work)
                if expected is None:
                    expected = m["data"]
                elif m["data"] != expected:
                    raise RuntimeError(f"stdout mismatch in {experiment}/{workload} d={dom} {comp}")
                rows.append((experiment, workload, dom, p, comp, m, sha(m["data"])))
    print(f"=== {experiment} ({workload}, pairs=1..{pairs}) ===", flush=True)
    base = {}
    for dom in domain_counts:
        line = []
        for comp in ("stock", "occ"):
            sub = [r[5] for r in rows if r[2] == dom and r[3] > 0 and r[4] == comp]
            w = statistics.median(x["wall_s"] for x in sub)
            c = statistics.median(x["cpu_s"] for x in sub)
            l = statistics.median(x["loadavg_1m"] for x in sub)
            if dom == domain_counts[0]:
                base[comp] = w
            sp = base[comp] / w
            line.append(f"{comp}: wall={w:.3f}s ({sp:.2f}x) cpu={c:.3f}s load1={l:.2f}")
        print(f"  d={dom}: " + " | ".join(line), flush=True)
    return rows


def run_stock_gc_probe(work, rb):
    rev = "2a884868ff69c13ecef8efecca9ba1102ff11a7f"
    ml, = rb.source("ocaml-multicore/domainslib", rev, ["test/spectralnorm2_multicore.ml"])
    gc_tail = b"""
let () =
  let s = Gc.quick_stat () in
  Printf.printf "gc minor_coll=%d major_coll=%d compactions=%d minor_words=%.0f promoted_words=%.0f\\n"
    s.minor_collections s.major_collections s.compactions s.minor_words s.promoted_words
"""
    results = []
    for label, src, pkg in [
        ("domainslib_n2000", ml + gc_tail, ["-package", "domainslib", "-linkpkg"]),
        ("raw_domain_n2000", RAW_DOMAIN_SPECTRALNORM + gc_tail, []),
        ("persistent_pool_n2000", PERSISTENT_POOL_SPECTRALNORM + gc_tail, []),
    ]:
        d = work / f"gc_{label}"
        d.mkdir()
        (d / "probe.ml").write_bytes(src)
        exe = d / "probe"
        subprocess.run(["ocamlfind", "ocamlopt", "-O3", *pkg, "probe.ml", "-o", str(exe)], cwd=d, check=True)
        print(f"=== Stock GC probe: {label} ===", flush=True)
        for dom in (1, 2, 4, 8):
            m = run_timed(str(exe), [str(dom), "2000"], cwd=d)
            lines = m["data"].decode().strip().splitlines()
            print(f"  d={dom}: wall={m['wall_s']:.3f}s cpu={m['cpu_s']:.3f}s (user={m['user_s']:.3f}s sys={m['sys_s']:.3f}s) | {lines[-1]}", flush=True)
            results.append({"probe": label, "domains": dom, "wall_s": m["wall_s"], "cpu_s": m["cpu_s"],
                            "user_s": m["user_s"], "sys_s": m["sys_s"], "gc_line": lines[-1]})
    return results


def main():
    choices = [
        "domainslib_n2000", "raw_domain_n2000", "persistent_pool_n2000",
        "domainslib_n4000", "raw_domain_n4000", "raw_domain_binarytrees",
    ]
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, default=ROOT / "docs/parallel-scaling-samples.csv")
    parser.add_argument("--gc-output", type=Path, default=ROOT / "docs/parallel-gc-probe.json")
    parser.add_argument("--only", nargs="+", choices=choices, default=choices)
    parser.add_argument("--no-gc-probe", action="store_true")
    args = parser.parse_args()

    selected = set(args.only)
    rb = load_module("rb", ROOT / "tools/runtime-bench.py")
    BUILD.mkdir(parents=True, exist_ok=True)
    all_rows = []
    gc_results = None
    with (BUILD / "lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        with tempfile.TemporaryDirectory(prefix="parallel-bench-") as tmp:
            tmp = Path(tmp)
            if selected & {"domainslib_n2000", "domainslib_n4000"}:
                dl_dir = tmp / "dl"
                dl_dir.mkdir()
                dl_stock, dl_occ = build_domainslib_binaries(dl_dir, rb)
            if selected & {"raw_domain_n2000", "raw_domain_n4000"}:
                raw_dir = tmp / "raw"
                raw_dir.mkdir()
                raw_stock, raw_occ = build_plain_binaries(raw_dir, "raw_spec.ml", RAW_DOMAIN_SPECTRALNORM, rb)
            if "persistent_pool_n2000" in selected:
                pool_dir = tmp / "pool"
                pool_dir.mkdir()
                pool_stock, pool_occ = build_plain_binaries(pool_dir, "pool_spec.ml", PERSISTENT_POOL_SPECTRALNORM, rb)
            if "raw_domain_binarytrees" in selected:
                bt_dir = tmp / "bt"
                bt_dir.mkdir()
                bt_stock, bt_occ = build_plain_binaries(bt_dir, "bt_par.ml", RAW_DOMAIN_BINARYTREES, rb)

            if "domainslib_n2000" in selected:
                all_rows.extend(run_scaling("domainslib_spectralnorm", "n2000", dl_dir, dl_stock, dl_occ, ["2000"], [1, 2, 4, 8], 6, rb))
            if "raw_domain_n2000" in selected:
                all_rows.extend(run_scaling("raw_domain_spectralnorm", "n2000", raw_dir, raw_stock, raw_occ, ["2000"], [1, 2, 4, 8], 6, rb))
            if "persistent_pool_n2000" in selected:
                all_rows.extend(run_scaling("persistent_pool_spectralnorm", "n2000", pool_dir, pool_stock, pool_occ, ["2000"], [1, 2, 4, 8], 4, rb))
            if "domainslib_n4000" in selected:
                all_rows.extend(run_scaling("domainslib_spectralnorm", "n4000", dl_dir, dl_stock, dl_occ, ["4000"], [1, 2, 4, 8], 4, rb))
            if "raw_domain_n4000" in selected:
                all_rows.extend(run_scaling("raw_domain_spectralnorm", "n4000", raw_dir, raw_stock, raw_occ, ["4000"], [1, 2, 4, 8], 4, rb))
            if "raw_domain_binarytrees" in selected:
                all_rows.extend(run_scaling("raw_domain_binarytrees", "depth17", bt_dir, bt_stock, bt_occ, ["17"], [1, 2, 4, 8], 4, rb))

            if not args.no_gc_probe:
                gc_results = run_stock_gc_probe(tmp, rb)

    args.output.parent.mkdir(parents=True, exist_ok=True)
    with args.output.open("w", newline="") as f:
        w = csv.writer(f, lineterminator="\n")
        w.writerow(["experiment", "workload", "domains", "pair", "compiler", "wall_s", "user_s", "sys_s", "cpu_s", "loadavg_1m", "stdout_sha256"])
        for exp, wl, dom, pair, comp, m, out_sha in all_rows:
            w.writerow([
                exp, wl, dom, pair, comp,
                f"{m['wall_s']:.9f}", f"{m['user_s']:.9f}", f"{m['sys_s']:.9f}", f"{m['cpu_s']:.9f}",
                f"{m['loadavg_1m']:.2f}", out_sha,
            ])
    if gc_results is not None:
        args.gc_output.write_text(json.dumps(gc_results, indent=2) + "\n")
    print(f"Wrote {args.output}", flush=True)


if __name__ == "__main__":
    main()
