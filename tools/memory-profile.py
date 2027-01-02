#!/usr/bin/env python3
"""Measure OCamlCC application ARC memory lifetimes vs process RSS separately from compiler memory."""

import argparse
import json
import os
import platform
import statistics
import subprocess
import sys
import tempfile
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
DEFAULT_OCC = ROOT / "build/bin/occ"
ALL_WORKLOADS = ("retained_slice", "copied_slice", "parse_discard", "foreign_buffer")


OCAML_PROBE = r'''
external arc_live : unit -> int = "ocamlcc_arc_live"
external arc_reuse : unit -> int = "ocamlcc_arc_reuse"
external arc_collect : unit -> int = "ocamlcc_arc_collect"
external arc_slab_count : unit -> int = "ocamlcc_arc_slab_count"
external arc_live_bytes : unit -> int = "ocamlcc_arc_live_bytes"
external arc_cycle_roots : unit -> int = "ocamlcc_arc_cycle_roots"
external arc_local_mag_slots : unit -> int = "ocamlcc_arc_local_magazine_slots"
external process_rss_bytes : unit -> int = "ocamlcc_process_rss_bytes"
external process_peak_rss_bytes : unit -> int = "ocamlcc_process_peak_rss_bytes"

let emit workload phase step =
  Printf.printf "SAMPLE\t%s\t%s\t%d\t%d\t%d\t%d\t%d\t%d\t%d\t%d\t%d\n%!"
    workload phase step
    (arc_live_bytes ())
    (arc_live ())
    (arc_slab_count ())
    (arc_local_mag_slots ())
    (arc_cycle_roots ())
    (arc_reuse ())
    (process_rss_bytes ())
    (process_peak_rss_bytes ())

type slice = { buf : bytes; off : int; len : int }

let run_retained_slice iters buf_bytes =
  ignore (arc_collect ());
  emit "retained_slice" "before" 0;
  let kept = ref [] in
  let stride = max 1 (iters / 4) in
  for i = 1 to iters do
    let b = Bytes.make buf_bytes 'a' in
    Bytes.set b (i mod buf_bytes) 'z';
    kept := { buf = b; off = 0; len = 16 } :: !kept;
    if i mod stride = 0 || i = iters then emit "retained_slice" "interval" i
  done;
  let sum = ref 0 in
  List.iter (fun s -> sum := !sum + Char.code (Bytes.get s.buf s.off)) !kept;
  emit "retained_slice" "peak_retained" !sum;
  kept := [];
  ignore (arc_collect ());
  emit "retained_slice" "after_release" iters

let run_copied_slice iters buf_bytes =
  ignore (arc_collect ());
  emit "copied_slice" "before" 0;
  let kept = ref [] in
  let stride = max 1 (iters / 4) in
  for i = 1 to iters do
    let b = Bytes.make buf_bytes 'a' in
    Bytes.set b 0 'c';
    let s = Bytes.sub_string b 0 (min 16 buf_bytes) in
    kept := s :: !kept;
    if i mod stride = 0 || i = iters then emit "copied_slice" "interval" i
  done;
  let sum = ref 0 in
  List.iter (fun s -> sum := !sum + String.length s) !kept;
  emit "copied_slice" "peak_retained" !sum;
  kept := [];
  ignore (arc_collect ());
  emit "copied_slice" "after_release" iters

type ast = Leaf of int | Pair of string * ast * ast

let rec build_ast depth seed =
  if depth <= 0 then Leaf seed
  else Pair ("node", build_ast (depth - 1) (seed + 1), build_ast (depth - 1) (seed + 2))

let rec eval_ast = function
  | Leaf n -> n
  | Pair (_, l, r) -> eval_ast l + eval_ast r

let run_parse_discard iters _buf_bytes =
  ignore (arc_collect ());
  emit "parse_discard" "before" 0;
  let sink = ref 0 in
  let stride = max 1 (iters / 4) in
  for i = 1 to iters do
    for j = 1 to 8 do
      let tree = build_ast 8 (i + j) in
      sink := !sink + eval_ast tree
    done;
    if i mod stride = 0 || i = iters then emit "parse_discard" "interval" i
  done;
  emit "parse_discard" "peak_retained" !sink;
  ignore (arc_collect ());
  emit "parse_discard" "after_release" iters

let run_foreign_buffer iters buf_bytes =
  ignore (arc_collect ());
  emit "foreign_buffer" "before" 0;
  let foreign_size = max (8 * 1024 * 1024) (buf_bytes * max 8 (iters * 2)) in
  let ba_ref = ref (Some (Bigarray.Array1.create Bigarray.char Bigarray.c_layout foreign_size)) in
  (match !ba_ref with
   | None -> ()
   | Some ba ->
       let i = ref 0 in
       while !i < foreign_size do
         Bigarray.Array1.set ba !i 'f';
         i := !i + 4096
       done;
       emit "foreign_buffer" "interval" (foreign_size / 2);
       emit "foreign_buffer" "peak_retained" foreign_size);
  ba_ref := None;
  ignore (arc_collect ());
  emit "foreign_buffer" "after_release" foreign_size

let () =
  let workload = Sys.argv.(1) in
  let iters = int_of_string Sys.argv.(2) in
  let buf_bytes = int_of_string Sys.argv.(3) in
  match workload with
  | "retained_slice" -> run_retained_slice iters buf_bytes
  | "copied_slice" -> run_copied_slice iters buf_bytes
  | "parse_discard" -> run_parse_discard iters buf_bytes
  | "foreign_buffer" -> run_foreign_buffer iters buf_bytes
  | other -> failwith ("unknown workload: " ^ other)
'''


def parse_samples(stdout):
    samples = []
    for line in stdout.splitlines():
        if not line.startswith("SAMPLE\t"):
            continue
        parts = line.split("\t")
        samples.append({
            "workload": parts[1],
            "phase": parts[2],
            "step": int(parts[3]),
            "arc_live_bytes": int(parts[4]),
            "arc_live_objects": int(parts[5]),
            "active_slabs": int(parts[6]),
            "local_magazine_slots": int(parts[7]),
            "cycle_roots": int(parts[8]),
            "reuse_hits": int(parts[9]),
            "rss_bytes": int(parts[10]),
            "peak_rss_bytes": int(parts[11]),
        })
    return samples


def spread_summary(values):
    ordered = sorted(values)
    return {
        "min": ordered[0],
        "median": int(statistics.median(ordered)),
        "max": ordered[-1],
    }


def summarize_run(workload, samples, buf_bytes, iters):
    before = next(s for s in samples if s["phase"] == "before")
    intervals = [s for s in samples if s["phase"] == "interval"]
    retained = next(s for s in samples if s["phase"] == "peak_retained")
    after = next(s for s in samples if s["phase"] == "after_release")
    peak_live = max(s["arc_live_bytes"] for s in samples)
    peak_slabs = max(s["active_slabs"] for s in samples)
    peak_rss = max(s["peak_rss_bytes"] for s in samples)
    live_delta = max(0, retained["arc_live_bytes"] - before["arc_live_bytes"])
    rss_delta = max(0, retained["rss_bytes"] - before["rss_bytes"])
    # Surface external memory not accounted for by ARC managed object headers/payloads.
    external_untracked = max(0, rss_delta - live_delta)
    if workload == "retained_slice":
        retaining_owner = "slice record list keeping entire backing Bytes payload alive"
    elif workload == "copied_slice":
        retaining_owner = "copied 16-byte string prefix only; backing Bytes dropped immediately"
    elif workload == "parse_discard":
        retaining_owner = "transient AST reclaimed immediately via ARC reuse"
    else:
        retaining_owner = "Bigarray C backing buffer outside ARC live_bytes payload counter"
    return {
        "retaining_owner": retaining_owner,
        "input_bytes": buf_bytes * iters if workload != "foreign_buffer" else retained["step"],
        "before": before,
        "intervals": intervals,
        "retained": retained,
        "after_release": after,
        "peak_arc_live_bytes": peak_live,
        "peak_active_slabs": peak_slabs,
        "peak_rss_bytes": peak_rss,
        "reuse_delta": max(0, after["reuse_hits"] - before["reuse_hits"]),
        "retained_arc_delta_bytes": live_delta,
        "retained_rss_delta_bytes": rss_delta,
        "external_untracked_bytes": external_untracked,
        "external_allocation_detected": external_untracked > max(live_delta * 2, 1024 * 1024),
    }


def run_suite(args):
    occ = Path(args.occ).resolve()
    if not occ.is_file():
        raise SystemExit(f"Missing occ binary: {occ}")
    buf_bytes = args.buf_kb * 1024
    with tempfile.TemporaryDirectory(prefix="occ-app-memory-") as tmp:
        tmp_path = Path(tmp)
        src = tmp_path / "probe.ml"
        exe = tmp_path / "probe.exe"
        src.write_text(OCAML_PROBE)
        compile_env = dict(os.environ, OCPKG_CACHE=str(tmp_path / "cache"), OCPKG_JOBS="1")
        subprocess.run(
            [str(occ), "build", str(src), "-o", str(exe)],
            cwd=tmp_path,
            env=compile_env,
            check=True,
            capture_output=True,
            text=True,
        )

        workloads = {}
        for name in args.workloads:
            runs = []
            for _ in range(args.runs):
                res = subprocess.run(
                    [str(exe), name, str(args.iterations), str(buf_bytes)],
                    cwd=tmp_path,
                    check=True,
                    capture_output=True,
                    text=True,
                )
                samples = parse_samples(res.stdout)
                runs.append(summarize_run(name, samples, buf_bytes, args.iterations))
            workloads[name] = {
                "runs": runs,
                "spread": {
                    "peak_arc_live_bytes": spread_summary([r["peak_arc_live_bytes"] for r in runs]),
                    "peak_active_slabs": spread_summary([r["peak_active_slabs"] for r in runs]),
                    "peak_rss_bytes": spread_summary([r["peak_rss_bytes"] for r in runs]),
                    "after_release_arc_live_bytes": spread_summary([r["after_release"]["arc_live_bytes"] for r in runs]),
                    "reuse_delta": spread_summary([r["reuse_delta"] for r in runs]),
                    "external_untracked_bytes": spread_summary([r["external_untracked_bytes"] for r in runs]),
                },
            }

        return {
            "kind": "application_memory",
            "target": f"{platform.system().lower()}-{platform.machine()}",
            "threads": 1,
            "allocator": "arc_slab_default",
            "input_size": {
                "iterations": args.iterations,
                "buf_kb": args.buf_kb,
            },
            "runs": args.runs,
            "sampling_note": (
                "Interval sampling can miss transient short peaks; slab capacity, external C/Bigarray "
                "buffers, and live ARC payloads account for separate memory costs, and peak process RSS "
                "comes separately from getrusage(RUSAGE_SELF)."
            ),
            "workloads": workloads,
        }


def format_text(report):
    lines = [
        f"kind: {report['kind']} target={report['target']} threads={report['threads']} "
        f"allocator={report['allocator']} runs={report['runs']}",
        f"note: {report['sampling_note']}",
    ]
    for name, data in report["workloads"].items():
        sp = data["spread"]
        lines.append(
            f"{name}: peak_arc_live={sp['peak_arc_live_bytes']['median']}B "
            f"after_release={sp['after_release_arc_live_bytes']['median']}B "
            f"peak_slabs={sp['peak_active_slabs']['median']} "
            f"reuse_delta={sp['reuse_delta']['median']} "
            f"peak_rss={sp['peak_rss_bytes']['median']}B "
            f"external_untracked={sp['external_untracked_bytes']['median']}B"
        )
    return "\n".join(lines)


def parse_kv(line):
    fields = {}
    for tok in line.split()[1:]:
        if "=" in tok:
            k, v = tok.split("=", 1)
            fields[k] = v
    return fields


def run_pause_latency(args):
    occ = Path(args.occ).resolve()
    if not occ.is_file():
        raise SystemExit(f"Missing occ binary: {occ}")
    src = ROOT / "tests/arc_pause_latency.ml"
    if not src.is_file():
        raise SystemExit(f"Missing pause latency source: {src}")
    with tempfile.TemporaryDirectory(prefix="occ-pause-latency-") as tmp:
        tmp_path = Path(tmp)
        exe = tmp_path / "arc_pause_latency.exe"
        compile_env = dict(os.environ, OCPKG_CACHE=str(tmp_path / "cache"), OCPKG_JOBS="1")
        subprocess.run(
            [str(occ), "build", str(src), "-o", str(exe)],
            cwd=tmp_path,
            env=compile_env,
            check=True,
            capture_output=True,
            text=True,
        )
        runs = []
        for _ in range(args.runs):
            res = subprocess.run(
                [str(exe)],
                cwd=tmp_path,
                check=True,
                capture_output=True,
                text=True,
            )
            entry = {}
            for line in res.stdout.splitlines():
                if line.startswith(("SUMMARY ", "FIBER_PAUSE_US ", "SLICE_PAUSE_US ", "MEMORY ", "FINALIZERS ")):
                    tag = line.split()[0].lower()
                    entry[tag] = parse_kv(line)
            runs.append(entry)
        return {
            "kind": "server_pause_latency",
            "target": f"{platform.system().lower()}-{platform.machine()}",
            "allocator": "arc_slab_default",
            "runs": args.runs,
            "samples": runs,
            "spread": {
                "fiber_pause_p50_us": spread_summary([int(r["fiber_pause_us"]["p50"]) for r in runs]),
                "fiber_pause_p95_us": spread_summary([int(r["fiber_pause_us"]["p95"]) for r in runs]),
                "fiber_pause_p99_us": spread_summary([int(r["fiber_pause_us"]["p99"]) for r in runs]),
                "fiber_pause_max_us": spread_summary([int(r["fiber_pause_us"]["max"]) for r in runs]),
                "slice_pause_p50_us": spread_summary([int(r["slice_pause_us"]["p50"]) for r in runs]),
                "slice_pause_p95_us": spread_summary([int(r["slice_pause_us"]["p95"]) for r in runs]),
                "slice_pause_p99_us": spread_summary([int(r["slice_pause_us"]["p99"]) for r in runs]),
                "slice_pause_max_us": spread_summary([int(r["slice_pause_us"]["max"]) for r in runs]),
                "peak_rss_bytes": spread_summary([int(r["memory"]["peak_rss"]) for r in runs]),
                "live_delta_objects": spread_summary([int(r["memory"]["live_delta"]) for r in runs]),
            },
        }


def format_pause_latency(report):
    sp = report["spread"]
    return "\n".join([
        f"kind: {report['kind']} target={report['target']} allocator={report['allocator']} runs={report['runs']}",
        f"fiber_pause_us: p50={sp['fiber_pause_p50_us']['median']} p95={sp['fiber_pause_p95_us']['median']} "
        f"p99={sp['fiber_pause_p99_us']['median']} max={sp['fiber_pause_max_us']['median']}",
        f"slice_pause_us: p50={sp['slice_pause_p50_us']['median']} p95={sp['slice_pause_p95_us']['median']} "
        f"p99={sp['slice_pause_p99_us']['median']} max={sp['slice_pause_max_us']['median']}",
        f"peak_rss_bytes={sp['peak_rss_bytes']['median']} live_delta_objects={sp['live_delta_objects']['median']}",
    ])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--occ", default=str(DEFAULT_OCC))
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--iterations", type=int, default=32)
    parser.add_argument("--buf-kb", type=int, default=128)
    parser.add_argument("--workloads", nargs="+", choices=ALL_WORKLOADS, default=list(ALL_WORKLOADS))
    parser.add_argument("--pause-latency", action="store_true",
                        help="Run hosted-server fiber/cycle/finalizer pause-latency benchmark")
    parser.add_argument("--json", action="store_true")
    args = parser.parse_args()
    if args.pause_latency:
        report = run_pause_latency(args)
        print(json.dumps(report, indent=2) if args.json else format_pause_latency(report))
        return
    report = run_suite(args)
    if args.json:
        print(json.dumps(report, indent=2))
    else:
        print(format_text(report))


if __name__ == "__main__":
    main()
