#!/usr/bin/env python3
"""Freeze compile fixtures and measure cold host and Stage 2 builds sequentially."""

import argparse
import hashlib
import json
import os
import platform
import re
import shutil
import signal
import statistics
import subprocess
import tempfile
import time
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
BUILD = ROOT / "build"
STAGE2 = BUILD / "bootstrap/stage2"
TOOLS = {"host": BUILD / "bin", "stage2": STAGE2}
WORKLOADS = ("single-occ", "multi-occ", "multi-ocpkg")
OPTIONAL_WORKLOADS = ("multi-occ-ppx",)
FIELDS = ("monotonic_ns", "rss_bytes", "peak_rss_bytes", "arc_live_bytes",
          "active_slabs", "local_magazine_slots", "cycle_roots")


def save_json(path, value):
    path.write_text(json.dumps(value, indent=2) + "\n")


def sha256(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def git(*args):
    return subprocess.check_output(["git", *args], cwd=ROOT, text=True).strip()


def copy_files(sources, destination):
    destination.mkdir(parents=True, exist_ok=True)
    for source in sources:
        shutil.copy2(source, destination / source.name)


def make_package(project, unit_count=24, functions=96):
    sources = project / "src"
    sources.mkdir(parents=True)
    (project / "ocpkg.mod").write_text(
        "module compile_memory\nkind exe\nentry src/main.ml\nsource src\nsnapshot fixture.snap\n")
    (project / "fixture.snap").write_text("schema 1\n")
    answers = [123] * functions
    for unit in range(unit_count):
        name = f"unit_{unit:02d}"
        (sources / (name + ".mli")).write_text(
            "".join(f"val step_{i} : int -> int\n" for i in range(functions)) +
            "val run : int -> int\n")
        imports = "x" if unit == 0 else f"Unit_{unit - 1:02d}.step_{{i}} x"
        body = [f"let step_{i} x =\n  let y = {imports.format(i=i)} in\n"
                f"  if y land 1 = 0 then y + {unit + i} else y lxor {3 * i + unit}\n"
                for i in range(functions)]
        body.append("let run x = " + " + ".join(f"step_{i} x" for i in range(functions)) + "\n")
        (sources / (name + ".ml")).write_text("".join(body))
        answers = [y + unit + i if y & 1 == 0 else y ^ (3 * i + unit)
                   for i, y in enumerate(answers)]
    (sources / "main.ml").write_text(f"let () = Printf.printf \"%d\\n\" (Unit_{unit_count - 1:02d}.run 123)\n")
    (project / "expected.txt").write_text(f"{sum(answers)}\n")


def prepare(fixture, *, package_units, package_functions):
    manifest = BUILD / "bootstrap/compiler-sources"
    parser = BUILD / "bootstrap/src/compiler-libs/parser.ml"
    resources = (manifest, parser, STAGE2 / "occ", STAGE2 / "stdlib/libocamlstdlib.a.opt",
                 STAGE2 / "compiler-libs/parse.cmi", STAGE2 / "unix/unix.cmi",
                 STAGE2 / "ocamlcc_objs/bigarray_header.ml", BUILD / "rt/libocamlrt.a")
    for path in resources:
        if not path.is_file():
            raise SystemExit(f"Missing {path}. Build the toolchain and bootstrap first.")
    if fixture.exists():
        raise SystemExit(f"Fixture already exists: {fixture}")
    fixture.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=".fixture-", dir=fixture.parent) as staging:
        staged = Path(staging) / "inputs"
        staged.mkdir()
        freeze_inputs(staged, manifest, parser, package_units, package_functions)
        staged.rename(fixture)


def freeze_inputs(fixture, manifest, parser, package_units, package_functions):
    shutil.copy2(parser, fixture / "parser.ml")
    sources = [ROOT / name for name in manifest.read_text().splitlines()
               if Path(name).parent == Path("lib")]
    copy_files([*sources, STAGE2 / "ocamlcc_objs/bigarray_header.ml"], fixture / "compiler")
    copy_files([*sorted((STAGE2 / "compiler-libs").glob("*.cmi")), STAGE2 / "unix/unix.cmi"],
               fixture / "interfaces")
    for directory, patterns in (("stdlib", ("*.cmi", "*.a", "*.a.opt", "*.o", "*.exports")),
                                ("rt", ("*.a", "*.o"))):
        source = STAGE2 / directory if directory == "stdlib" else BUILD / directory
        copy_files([path for pattern in patterns for path in sorted(source.glob(pattern))],
                   fixture / directory)
    make_package(fixture / "package", package_units, package_functions)
    save_json(fixture / "manifest.json", {
        "revision": git("rev-parse", "HEAD"), "platform": platform.platform(),
        "package_units": package_units, "functions_per_unit": package_functions,
        "files": {str(p.relative_to(fixture)): sha256(p) for p in sorted(fixture.rglob("*")) if p.is_file()},
    })


def preflight():
    commands = subprocess.check_output(["ps", "-axo", "pid=,comm="], text=True)
    heavy = {"bench-occ", "bench-stock", "llmopt"}
    for row in commands.splitlines():
        pid, command = row.split(maxsplit=1)
        if Path(command).name in heavy:
            raise SystemExit(f"Active benchmark process {pid} ({command})")


def wait_for_idle(timeout):
    deadline = time.monotonic() + timeout
    observed = None
    while True:
        try:
            preflight()
        except SystemExit as error:
            if observed != str(error):
                observed = str(error)
                print(observed, flush=True)
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise SystemExit(f"Preflight timed out waiting for {observed.lower()}")
            time.sleep(min(2, remaining))
        else:
            return


def run_logged(command, *, cwd, env, log, timeout):
    wait_for_idle(timeout)
    start = time.monotonic()
    with log.open("wb") as output:
        child = subprocess.Popen(command, cwd=cwd, env=env, stdout=output, stderr=output,
                                 start_new_session=True)
        print(f"{log.parent.name}/{log.name} PID {child.pid}", flush=True)
        try:
            code = child.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            os.killpg(child.pid, signal.SIGKILL)
            child.wait()
            status, code = "timeout", 124
        else:
            status = "passed" if code == 0 else "failed"
    result = {"pid": child.pid, "status": status, "exit_code": code,
              "wall_seconds": round(time.monotonic() - start, 6), "command": list(map(str, command)),
              "cwd": str(cwd), "log": str(log)}
    save_json(log.with_suffix(".json"), result)
    if code != 0:
        raise SystemExit(f"{status} ({code}), PID {child.pid}, {log}")
    return result


def trace_metrics(log, system, *, require_checkpoints):
    checkpoints = []
    peak = None
    for line in log.read_text(errors="replace").splitlines():
        if line.startswith("occ-memory\t"):
            _, unit, stage, *values = line.split("\t")
            row = {name: int(value) for name, value in zip(FIELDS, values, strict=True)}
            checkpoints.append({"unit": unit, "stage": stage, **row})
        elif system == "Darwin":
            match = re.fullmatch(r"\s*(\d+)\s+maximum resident set size\s*", line)
            if match:
                peak = int(match[1])
        else:
            match = re.fullmatch(r"\s*Maximum resident set size \(kbytes\):\s*(\d+)\s*", line)
            if match:
                peak = 1024 * int(match[1])
    if not peak or (require_checkpoints and not checkpoints):
        raise SystemExit(f"Missing RSS or compiler checkpoints in {log}")
    return peak, checkpoints


def stage_tools(toolchain, output, fixture, qbe):
    bin_dir = output / "bin"
    copy_files([toolchain / name for name in ("occ", "ocpkg")], bin_dir)
    library = output / "lib/occ"
    library.mkdir(parents=True)
    shutil.copy2(qbe, library / "qbe")
    for name in ("stdlib", "rt"):
        (library / name).symlink_to(fixture / name, target_is_directory=True)
    return bin_dir


def measure(case, fixture, bin_dir, output, timeout, profile):
    output.mkdir()
    system = platform.system()
    time_args = ["/usr/bin/time", "-l" if system == "Darwin" else "-v"]
    stdlib = fixture / "stdlib"
    include = ["-I", stdlib, "-I", fixture / "interfaces"]
    env = {**os.environ, "LC_ALL": "C", "OCC_MEMORY_PROFILE": str(int(profile))}
    for name in ("OCAMLCC_QBE", "OCAMLCC_RUNTIME_DIR", "OCAMLCC_STDLIB_DIR", "OCC_CACHE"):
        env.pop(name, None)
    cwd = fixture
    if case == "single-occ":
        artifact = output / "parser.ssa"
        command = [bin_dir / "occ", "compile", "--nostdlib", "--mod", *include,
                   fixture / "parser.ml", "-o", artifact]
    elif case in ("multi-occ", "multi-occ-ppx"):
        artifact = output / "compiler.a"
        ppx = ["--ppx", "/bin/cp"] if case == "multi-occ-ppx" else []
        command = [bin_dir / "occ", "build", "--static", "--no-cache", "--stdlib-dir", stdlib,
                   "--work-dir", output / "units", *include[2:], *ppx,
                   *sorted((fixture / "compiler").iterdir()), "-o", artifact]
    else:
        artifact = output / "fixture"
        cwd = output / "project"
        shutil.copytree(fixture / "package", cwd)
        env["OCPKG_CACHE"] = str(output / "cache")
        ocpkg = bin_dir / "ocpkg"
        for name, args in (("tidy", ["tidy"]), ("vendor", ["vendor", "--offline"])):
            run_logged([ocpkg, *args], cwd=cwd, env=env, log=output / f"{name}.log", timeout=timeout)
        command = [ocpkg, "build", "--no-progress", "-o", artifact]
    log = output / "time.log"
    receipt = run_logged([*time_args, *command], cwd=cwd, env=env, log=log, timeout=timeout)
    peak, checkpoints = trace_metrics(log, system, require_checkpoints=profile)
    if case == "multi-ocpkg":
        program_log = output / "program.log"
        run_logged([artifact], cwd=cwd, env=env, log=program_log, timeout=timeout)
        if program_log.read_bytes() != (cwd / "expected.txt").read_bytes():
            raise SystemExit(f"Unexpected program output in {program_log}")
    checkpoint_peak = max((row["peak_rss_bytes"] for row in checkpoints), default=None)
    receipt.update({"peak_rss_bytes": peak, "artifact": str(artifact), "sha256": sha256(artifact),
                    "checkpoint_peak_rss_bytes": checkpoint_peak, "checkpoints": checkpoints})
    save_json(output / "result.json", receipt)
    return receipt


def run(args):
    if platform.system() not in ("Darwin", "Linux"):
        raise SystemExit("This benchmark supports macOS and Linux.")
    fixture = args.fixture.resolve()
    manifest_path = fixture / "manifest.json"
    files = json.loads(manifest_path.read_text())["files"]
    observed = {str(path.relative_to(fixture)): path for path in fixture.rglob("*")
                if path != manifest_path and path.is_file()}
    extra = min(observed.keys() - files.keys(), default=None)
    if extra is not None:
        raise SystemExit(f"Unexpected compile fixture input: {observed[extra]}")
    for name, digest in files.items():
        if name not in observed or sha256(observed[name]) != digest:
            raise SystemExit(f"Compile fixture changed: {name}")
    output = args.output.resolve()
    output.mkdir(parents=True)
    save_json(output / "run.json", {"revision": git("rev-parse", "HEAD"),
                                    "worktree": git("status", "--short"), "profile": args.profile,
                                    "fixture": str(fixture), "manifest_sha256": sha256(manifest_path),
                                    "platform": platform.platform(), "repeat": args.repeat,
                                    "OCPKG_JOBS": os.environ.get("OCPKG_JOBS")})
    summary = []
    for name in args.toolchain:
        toolchain = args.host_bin if name == "host" else args.stage2_bin
        tools = stage_tools(toolchain.resolve(), output / name, fixture, args.qbe.resolve())
        binaries = [*sorted(tools.iterdir()), output / name / "lib/occ/qbe"]
        save_json(output / name / "tools.json", {p.name: sha256(p) for p in binaries})
        for case in args.workload:
            rows = [measure(case, fixture, tools, output / name / f"{case}-{i}", args.timeout, args.profile)
                    for i in range(1, args.repeat + 1)]
            if args.profile and any((entry["arc_live_bytes"] < 0) != (name == "host")
                                    for row in rows for entry in row["checkpoints"]):
                raise SystemExit(f"Compiler checkpoints disagree with the {name} toolchain label")
            summary.append({"toolchain": name, "workload": case,
                            "median_peak_rss_bytes": statistics.median(r["peak_rss_bytes"] for r in rows),
                            "median_wall_seconds": statistics.median(r["wall_seconds"] for r in rows),
                            "runs": [str(Path(row["log"]).with_name("result.json")) for row in rows]})
            save_json(output / "summary.json", summary)
            print(json.dumps(summary[-1]), flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    actions = parser.add_subparsers(dest="action", required=True)
    freeze = actions.add_parser("prepare", help="freeze the compiler and package workloads")
    freeze.add_argument("fixture", type=Path)
    freeze.add_argument("--package-units", type=int, default=24)
    freeze.add_argument("--package-functions", type=int, default=96)
    bench = actions.add_parser("run", help="run a cold matrix on an existing fixture")
    bench.add_argument("fixture", type=Path)
    bench.add_argument("output", type=Path)
    bench.add_argument("--toolchain", choices=TOOLS, nargs="+", default=list(TOOLS))
    bench.add_argument("--workload", choices=WORKLOADS + OPTIONAL_WORKLOADS, nargs="+", default=WORKLOADS)
    bench.add_argument("--host-bin", type=Path, default=TOOLS["host"])
    bench.add_argument("--stage2-bin", type=Path, default=TOOLS["stage2"])
    bench.add_argument("--qbe", type=Path, default=BUILD / "qbe/qbe")
    bench.add_argument("--repeat", type=int, default=3)
    bench.add_argument("--timeout", type=int, default=900)
    bench.add_argument("--profile", action=argparse.BooleanOptionalAction, default=True)
    args = parser.parse_args()
    if args.action == "prepare":
        if args.package_units < 1 or args.package_functions < 1:
            parser.error("package units and functions must be positive")
        prepare(args.fixture.resolve(), package_units=args.package_units, package_functions=args.package_functions)
    else:
        if args.repeat < 1 or args.timeout < 1:
            parser.error("--repeat and --timeout must be positive")
        run(args)


if __name__ == "__main__":
    main()
