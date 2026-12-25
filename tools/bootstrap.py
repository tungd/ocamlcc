#!/usr/bin/env python3
"""Build the native compiler in three stages and verify the Stage 2/3 fixed point."""

from __future__ import annotations

import argparse
import dataclasses
import json
import os
import platform
import shlex
import shutil
import signal
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(ROOT / "tools"))
import stdlib_compat  # noqa: E402


BUILD = ROOT / "build"
BOOT = BUILD / "bootstrap"
VENDOR_STDLIB = ROOT / "vendor/ocaml-stdlib/src"
OVERLAY = ROOT / "stdlib/overlay"
ARC_UNIX = ROOT / "packages/ports/arc-unix"
EXAMPLES = ("hello", "fib", "closures", "exn", "fiber_test", "fiber_io", "primitives_test")
MULTI_MODULE = ("mod_lib.mli", "mod_lib.ml", "mod_main.ml")


@dataclasses.dataclass
class UnitStatus(stdlib_compat.CompileResult):
    layer: str
    module: str
    seconds: float = 0.0


def detect_zstd_flags() -> tuple[list[str], list[str]]:
    def try_pkg_config(flag: str) -> list[str] | None:
        if not shutil.which("pkg-config"):
            return None
        p = subprocess.run(
            ["pkg-config", flag, "libzstd"], capture_output=True, text=True
        )
        if p.returncode == 0 and p.stdout.strip():
            return shlex.split(p.stdout.strip())
        return None

    cflags = try_pkg_config("--cflags")
    libs = try_pkg_config("--libs")
    if cflags is not None and libs is not None:
        return cflags, libs

    # Fallback: check common prefixes on macOS/Linux.
    for prefix in ("/opt/local", "/opt/homebrew", "/usr/local", "/usr"):
        inc = Path(prefix) / "include" / "zstd.h"
        if inc.is_file():
            return [f"-I{prefix}/include"], [f"-L{prefix}/lib", "-lzstd"]
    return [], ["-lzstd"]


CommandRunner = stdlib_compat.CommandRunner


def first_err(res: subprocess.CompletedProcess[str]) -> str:
    if res.returncode < 0 and not res.stderr and not res.stdout:
        return f"terminated by signal {-res.returncode} ({signal.strsignal(-res.returncode)})"
    return stdlib_compat.extract_first_error(res.stderr, res.stdout)


def generate_bigarray_header_ml(out_path: Path) -> None:
    hdr = (ROOT / "runtime" / "ocamlcc_bigarray_types.h").read_text(encoding="utf-8")
    out_path.write_text(f"let contents = {{|{hdr}|}}\n", encoding="utf-8")


def ensure_fetched(src_dir: Path, tarball: Path | None) -> dict:
    cmd = [sys.executable, str(ROOT / "tools" / "fetch-ocaml-compiler-libs.py"), "--out", str(src_dir)]
    if tarball is not None:
        cmd += ["--tarball", str(tarball)]
    p = subprocess.run(cmd, text=True)
    if p.returncode != 0:
        raise RuntimeError("fetch-ocaml-compiler-libs.py failed")
    return json.loads((src_dir / "MANIFEST.json").read_text(encoding="utf-8"))


def build_stage(
    stage_name: str,
    compiler: Path,
    qbe: Path,
    qbe_target: str,
    rt_archive: Path,
    src_dir: Path,
    manifest: dict,
    stage_dir: Path,
    timeout: int,
    compiler_sources: list[Path],
    reuse_stdlib: Path | None = None,
    previous_stage: Path | None = None,
    stop_on_error: bool = False,
    only_compiler_libs: bool = False,
) -> tuple[bool, list[UnitStatus], Path | None]:
    print(f"\n=== {stage_name}: compiler={compiler} ===", flush=True)
    if stage_dir.exists():
        shutil.rmtree(stage_dir)
    stage_dir.mkdir(parents=True, exist_ok=True)
    runner = CommandRunner(stage_dir / "logs", timeout=timeout)

    statuses: list[UnitStatus] = []

    def reuse(subdir: str) -> Path | None:
        return previous_stage / subdir if previous_stage is not None else None

    def fail() -> tuple[bool, list[UnitStatus], None]:
        write_stage_report(stage_dir, stage_name, statuses, None)
        return False, statuses, None

    def compile_interface(source: Path, out_dir: Path, includes: list[Path]) -> str | None:
        result = stdlib_compat.compile_interface(
            runner.run, compiler, source, out_dir / source.stem, includes
        )
        return first_err(result) if result.returncode else None

    def interface_failure(layer: str, modname: str, error: str) -> None:
        statuses.append(UnitStatus(layer, modname, **dataclasses.asdict(stdlib_compat.CompileResult.skipped(error))))

    def compile_module(layer, modname, source, out_dir, includes, *, entry=False, emit_cmi=False):
        started = time.monotonic()
        prefix = out_dir / source.stem
        ssa = out_dir / f"{source.stem}.ssa"
        flags = ["--nostdlib", *stdlib_compat.include_flags(includes)]
        if not entry:
            flags.append("--mod")
        if emit_cmi:
            flags += ["--cmi-prefix", str(prefix)]
        result = stdlib_compat.compile_implementation(
            runner.run, compiler, qbe, qbe_target, source, ssa, flags, reuse(out_dir.name), first_err)
        status = UnitStatus(layer, modname, time.monotonic() - started, **dataclasses.asdict(result))
        statuses.append(status)
        return status, ssa.with_suffix(".o") if status.as_ok else None

    # 1. Canonical stdlib with the ARC overlay.
    # Use a stage-invariant prepared-source directory so embedded [assert]
    # [__FILE__] paths match bit-for-bit across stages.
    stdlib_dir = stage_dir / "stdlib"
    stdlib_work_src = stage_dir.parent / "stdlib_src"
    if reuse_stdlib is not None and (reuse_stdlib / "libocamlstdlib.a").is_file():
        print(f"[{stage_name}] Reusing stdlib_compat from {reuse_stdlib}", flush=True)
        shutil.copytree(reuse_stdlib, stdlib_dir)
        stdlib_archive = stdlib_dir / "libocamlstdlib.a"
    else:
        print(f"[{stage_name}] Compiling the canonical stdlib...", flush=True)
        stdlib_runner = CommandRunner(stage_dir / "logs" / "stdlib", timeout=timeout)
        t0 = time.monotonic()
        mod_results, _objs = stdlib_compat.compile_stdlib(
            ocamlcc=compiler,
            qbe=qbe,
            qbe_target=qbe_target,
            vendor_src=VENDOR_STDLIB,
            overlay_dir=OVERLAY,
            out_dir=stdlib_dir,
            work_src=stdlib_work_src,
            run=stdlib_runner.run,
            reuse_objects=reuse("stdlib"),
        )
        stdlib_dt = time.monotonic() - t0
        stdlib_ok = sum(1 for r in mod_results if r.as_ok)
        print(
            f"[{stage_name}] stdlib_compat: {stdlib_ok}/{len(mod_results)} passed ({stdlib_dt:.1f}s)",
            flush=True,
        )
        for r in mod_results:
            fields = dataclasses.asdict(r)
            for key in ("base", "prefix", "source_layer"):
                del fields[key]
            statuses.append(UnitStatus("stdlib", r.prefix, **fields))
            if not r.as_ok:
                print(f"  FAIL stdlib/{r.prefix} ({r.stage_failed}): {r.error}", flush=True)
                if stop_on_error:
                    return fail()
        stdlib_archive = stdlib_dir / "libocamlstdlib.a"
        if stdlib_ok != len(mod_results):
            return fail()

    # 2. compiler-libs.common (109 .mli + 105 .ml)
    comp_src = src_dir / "compiler-libs"
    comp_out = stage_dir / "compiler-libs"
    comp_out.mkdir(parents=True, exist_ok=True)
    mli_order: list[str] = manifest["mli_order"]
    comp_modules: list[str] = manifest["modules"]

    print(
        f"[{stage_name}] Compiling compiler-libs .mli ({len(mli_order)} interfaces)...",
        flush=True,
    )
    mli_failed: dict[str, str] = {}
    t_mli = time.monotonic()
    for mod in mli_order:
        base = mod[0].lower() + mod[1:]
        mli_path = comp_src / f"{base}.mli"
        err = compile_interface(mli_path, comp_out, [stdlib_dir, comp_out])
        if err is not None:
            mli_failed[mod] = err
            print(f"  FAIL mli {mod}: {err}", flush=True)
            if stop_on_error:
                interface_failure("compiler-libs", mod, err)
                return fail()
    print(
        f"[{stage_name}] compiler-libs .mli: {len(mli_order) - len(mli_failed)}/{len(mli_order)} passed ({time.monotonic() - t_mli:.1f}s)",
        flush=True,
    )

    print(
        f"[{stage_name}] Compiling compiler-libs .ml ({len(comp_modules)} modules)...",
        flush=True,
    )
    comp_objs: list[Path] = []
    t_ml = time.monotonic()
    for idx, mod in enumerate(comp_modules, 1):
        base = mod[0].lower() + mod[1:]
        if mod in mli_failed:
            interface_failure("compiler-libs", mod, mli_failed[mod])
            continue
        st, obj = compile_module("compiler-libs", mod, comp_src / f"{base}.ml",
                                 comp_out, [stdlib_dir, comp_out])
        if st.as_ok and obj is not None:
            comp_objs.append(obj)
            if idx % 20 == 0 or idx == len(comp_modules) or st.seconds >= 2.0:
                print(
                    f"  [{idx:3d}/{len(comp_modules)}] PASS {mod} ({st.seconds:.2f}s)",
                    flush=True,
                )
        else:
            print(
                f"  [{idx:3d}/{len(comp_modules)}] FAIL {mod} ({st.stage_failed}, {st.seconds:.2f}s): {st.error}",
                flush=True,
            )
            if stop_on_error:
                return fail()

    comp_pass = len(comp_objs)
    print(
        f"[{stage_name}] compiler-libs .ml: {comp_pass}/{len(comp_modules)} passed ({time.monotonic() - t_ml:.1f}s)",
        flush=True,
    )
    comp_archive = comp_out / "libocamlcommon.a"
    if comp_objs:
        runner.run(["ar", "rcs", str(comp_archive), *[str(o) for o in comp_objs]])

    if only_compiler_libs or comp_pass != len(comp_modules) or mli_failed:
        ok = (comp_pass == len(comp_modules)) and not mli_failed
        write_stage_report(stage_dir, stage_name, statuses, None)
        return ok, statuses, None

    # 3. ARC Unix and compiler-only C stubs
    unix_out = stage_dir / "unix"
    unix_out.mkdir(parents=True, exist_ok=True)
    err = compile_interface(ARC_UNIX / "unix.mli", unix_out, [stdlib_dir])
    if err is not None:
        interface_failure("unix", "Unix", err)
        return fail()
    st_unix, unix_obj = compile_module("unix", "Unix", ARC_UNIX / "unix.ml", unix_out,
                                        [stdlib_dir, unix_out])
    if not st_unix.as_ok or unix_obj is None:
        print(f"  FAIL unix/Unix ({st_unix.stage_failed}): {st_unix.error}", flush=True)
        return fail()

    zstd_cflags, zstd_libs = detect_zstd_flags()
    unix_stubs_obj = unix_out / "unix_stubs.o"
    stubs_obj = stage_dir / "compiler_stubs.o"
    digest_stub_obj = stage_dir / "digest_stat.o"
    sha256_stub_obj = stage_dir / "sha256_stub.o"
    qbe_stub_obj = stage_dir / "qbe_embed_stub.o"
    profile_stub_obj = stage_dir / "compile_profile_stub.o"
    stubs = (
        (ARC_UNIX / "unix_stubs.c", unix_stubs_obj, []),
        (ROOT / "bootstrap/stubs/compiler_stubs.c", stubs_obj, zstd_cflags),
        (ROOT / "lib/digest_stat.c", digest_stub_obj, ["-DOCAMLCC_CAML_ALLOC"]),
        (ROOT / "lib/sha256_stub.c", sha256_stub_obj, ["-DOCAMLCC_CAML_ALLOC"]),
        (ROOT / "lib/qbe_embed_stub.c", qbe_stub_obj,
         ["-DOCAMLCC_CAML_ALLOC", f"-I{ROOT / 'vendor' / 'qbe'}"]),
        (ROOT / "lib/compile_profile_stub.c", profile_stub_obj, ["-DOCAMLCC_CAML_ALLOC"]),
    )
    for source, obj, flags in stubs:
        result = runner.run([
            "cc", "-std=c11", "-O2", "-g", "-fPIC", "-Wall", "-Wextra", "-Werror",
            f"-I{ROOT / 'runtime'}", *flags, "-c", str(source), "-o", str(obj),
        ])
        if result.returncode:
            print(f"  FAIL {source.name}: {first_err(result)}", flush=True)
            return fail()

    # 4. ocamlcc itself
    occ_out = stage_dir / "ocamlcc_objs"
    occ_out.mkdir(parents=True, exist_ok=True)
    gen_ba = occ_out / "bigarray_header.ml"
    generate_bigarray_header_ml(gen_ba)

    sources = [gen_ba if path == Path("$host/generated/bigarray_header.ml") else ROOT / path
               for path in compiler_sources]
    interfaces = {path.stem for path in sources if path.suffix == ".mli"}
    units = sum(path.suffix == ".ml" for path in sources)
    print(f"[{stage_name}] Compiling ocamlcc ({units} modules)...", flush=True)
    occ_objs: list[Path] = []
    failed_interfaces = set()
    include_dirs = [stdlib_dir, comp_out, unix_out, occ_out]
    for source in sources:
        base = source.stem
        mod = base[0].upper() + base[1:]
        if source.suffix == ".mli":
            err = compile_interface(source, occ_out, include_dirs)
            if err is not None:
                failed_interfaces.add(base)
                interface_failure("ocamlcc", mod, err)
                print(f"  FAIL ocamlcc mli {mod}: {err}", flush=True)
                if stop_on_error:
                    return fail()
            continue
        if base in failed_interfaces:
            continue

        entry = source == ROOT / "bin/main.ml"
        st, obj = compile_module("ocamlcc", mod, source, occ_out, include_dirs,
                                 entry=entry, emit_cmi=base not in interfaces and not entry)
        if obj is not None:
            occ_objs.append(obj)
            print(f"  PASS ocamlcc/{mod} ({st.seconds:.2f}s)", flush=True)
        else:
            print(f"  FAIL ocamlcc/{mod} ({st.stage_failed}): {st.error}", flush=True)
            if stop_on_error:
                return fail()

    if len(occ_objs) != units or failed_interfaces:
        return fail()

    # 5. Link the compiler executable
    bin_path = stage_dir / "occ"
    sys_libs = ["-lm", "-pthread"]
    # Darwin reserves the initial stack from the Mach-O executable header.
    stack_flags = ["-Wl,-stack_size,0x4000000"] if platform.system() == "Darwin" else []
    link_cmd = [
        "cc",
        *[str(o) for o in occ_objs],
        str(unix_obj),
        str(unix_stubs_obj),
        str(stubs_obj),
        str(digest_stub_obj),
        str(sha256_stub_obj),
        str(qbe_stub_obj),
        str(profile_stub_obj),
        str(ROOT / "build" / "qbe" / "libqbe.a"),
        str(comp_archive),
        str(stdlib_archive),
        str(rt_archive),
        *zstd_libs,
        *sys_libs,
        *stack_flags,
        "-o",
        str(bin_path),
    ]
    print(f"[{stage_name}] Linking {bin_path}...", flush=True)
    p_link = runner.run(link_cmd)
    if p_link.returncode != 0:
        print(f"  FAIL link {bin_path}: {first_err(p_link)}", flush=True)
        return fail()

    size_kb = bin_path.stat().st_size / 1024.0
    print(f"[{stage_name}] Linked {bin_path} ({size_kb:.1f} KiB)", flush=True)
    write_stage_report(stage_dir, stage_name, statuses, bin_path)
    return True, statuses, bin_path


def write_stage_report(
    stage_dir: Path, stage_name: str, statuses: list[UnitStatus], bin_path: Path | None
) -> None:
    passed = sum(1 for s in statuses if s.as_ok)
    total = len(statuses)
    data = {
        "stage": stage_name,
        "binary": str(bin_path) if bin_path else None,
        "passed": passed,
        "total": total,
        "units": [dataclasses.asdict(s) for s in statuses],
    }
    (stage_dir / "report.json").write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")
    lines = [
        f"# Bootstrap Report ({stage_name})",
        "",
        f"- Units passed: `{passed}/{total}`",
        f"- Binary: `{bin_path}`" if bin_path else "- Binary: *(not linked)*",
        "",
        "| Layer | Module | `.mli` | `.ml` | `qbe` | `as` | Seconds | Error |",
        "|---|---|---:|---:|---:|---:|---:|---|",
    ]
    for s in statuses:
        if not s.as_ok:
            lines.append(
                f"| `{s.layer}` | `{s.module}` | {'PASS' if s.mli_ok else 'FAIL'} | "
                f"{'PASS' if s.ml_ok else 'FAIL'} | {'PASS' if s.qbe_ok else 'FAIL'} | "
                f"{'PASS' if s.as_ok else 'FAIL'} | {s.seconds:.2f} | {s.error} |"
            )
    if passed == total:
        lines.append("| *all* | *all* | PASS | PASS | PASS | PASS | — | *(0 failures)* |")
    (stage_dir / "report.md").write_text("\n".join(lines) + "\n", encoding="utf-8", errors="backslashreplace")


def verify_fixed_point(stage1_dir: Path, stage2_dir: Path) -> tuple[bool, list[str]]:
    diffs: list[str] = []
    checked = 0
    for subdir in ("stdlib", "compiler-libs", "unix", "ocamlcc_objs"):
        d1 = stage1_dir / subdir
        d2 = stage2_dir / subdir
        for ext in ("*.ssa", "*.s"):
            f1s = sorted(d1.glob(ext))
            f2s = sorted(d2.glob(ext))
            names1 = [p.name for p in f1s]
            names2 = [p.name for p in f2s]
            if names1 != names2:
                diffs.append(f"{subdir}/{ext}: file set mismatch ({len(names1)} vs {len(names2)})")
                continue
            for p1, p2 in zip(f1s, f2s):
                checked += 1
                if p1.read_bytes() != p2.read_bytes():
                    diffs.append(f"{subdir}/{p1.name}")
    print(
        f"[verify] Fixed-point comparison: {checked} files checked, {len(diffs)} differences",
        flush=True,
    )
    for d in diffs[:20]:
        print(f"  DIFF: {d}", flush=True)
    return len(diffs) == 0, diffs


def check_output(runner: CommandRunner, exe: Path, fixture: str) -> bool:
    result = runner.run([str(exe)])
    expected = (ROOT / "tests" / f"{fixture}.expected").read_text(encoding="utf-8")
    if result.returncode != 0 or result.stdout != expected:
        print(f"  FAIL {exe.name}: rc={result.returncode} out={result.stdout!r}", flush=True)
        return False
    return True


def check_commands(runner: CommandRunner, commands: list[list[str]]) -> bool:
    for cmd in commands:
        result = runner.run(cmd)
        if result.returncode != 0:
            print(f"  FAIL {shlex.join(cmd)}: {first_err(result)}", flush=True)
            return False
    return True


def check_example(runner, compiler, out_dir, stdlib_dir, qbe, qbe_target, name):
    ssa = out_dir / f"{name}.ssa"
    asm = out_dir / f"{name}.s"
    exe = out_dir / name
    return check_commands(runner, [
        [str(compiler), "compile", "--nostdlib", "-I", str(stdlib_dir),
         str(ROOT / "examples" / f"{name}.ml"), "-o", str(ssa)],
        [str(qbe), "-t", qbe_target, "-o", str(asm), str(ssa)],
        ["cc", str(asm), str(stdlib_dir / "libocamlstdlib.a"), str(BUILD / "rt/libocamlrt.a"),
         "-lm", "-pthread", "-o", str(exe)],
    ]) and check_output(runner, exe, name)


def check_multi_module(runner, compiler, exe, stdlib_dir, qbe):
    return check_commands(runner, [[
        str(compiler), "build", "--no-cache", "--qbe", str(qbe),
        "--runtime-objects-dir", str(BUILD / "rt"), "--stdlib-dir", str(stdlib_dir),
        *[str(ROOT / "examples" / name) for name in MULTI_MODULE], "-o", str(exe),
    ]]) and check_output(runner, exe, "mod_main")


def smoke_test_compiler(compiler, stage_dir, qbe, qbe_target, timeout):
    smoke_dir = stage_dir / "smoke"
    smoke_dir.mkdir()
    runner = CommandRunner(stage_dir / "logs" / "smoke", timeout)
    stdlib_dir = stage_dir / "stdlib"
    if not check_example(runner, compiler, smoke_dir, stdlib_dir, qbe, qbe_target, "hello"):
        return False
    if not check_multi_module(runner, compiler, smoke_dir / "mod_app", stdlib_dir, qbe):
        return False

    # The bootstrap compiler must also read stock OCaml's compressed .cmi files.
    host_stdlib = runner.run(["ocamlopt", "-where"])
    if host_stdlib.returncode != 0:
        print(f"  FAIL ocamlopt -where: {first_err(host_stdlib)}", flush=True)
        return False
    if not check_commands(runner, [[
        str(compiler), "compile", "--nostdlib", "-I", host_stdlib.stdout.strip(),
        str(ROOT / "examples/hello.ml"), "-o", str(smoke_dir / "hello_hostcmi.ssa"),
    ]]):
        return False
    print("[smoke] PASS (hello, multi-module driver build, host zstd .cmi interop)", flush=True)
    return True


def validate_stage2(stage2_dir, stage3_dir, qbe, qbe_target, timeout):
    compiler = stage2_dir / "occ"
    stdlib_out = stage3_dir / "stdlib"
    stdlib_a = stdlib_out / "libocamlstdlib.a"
    rt_a = BUILD / "rt/libocamlrt.a"
    val_dir = stage2_dir / "validate"
    log_dir = stage2_dir / "logs" / "validate"
    for directory in (val_dir, log_dir):
        if directory.exists():
            shutil.rmtree(directory)
    val_dir.mkdir()
    runner = CommandRunner(log_dir, timeout)

    for name in EXAMPLES:
        if not check_example(runner, compiler, val_dir, stdlib_out, qbe, qbe_target, name):
            return False
    if not check_multi_module(runner, compiler, val_dir / "mod_main", stdlib_out, qbe):
        return False

    # Validate the exported C ABI as well as OCaml callers.
    bindgen = val_dir / "bindgen_lib"
    mli = ROOT / "examples/bindgen_lib.mli"
    ml = mli.with_suffix(".ml")
    ssa, asm, header = (bindgen.with_suffix(ext) for ext in (".ssa", ".s", ".h"))
    shim = val_dir / "bindgen_lib_shim.c"
    host = val_dir / "bindgen_host"
    compile_flags = ["--nostdlib", "-I", str(stdlib_out)]
    cmi_prefix = ["--cmi-prefix", str(bindgen)]
    if not check_commands(runner, [
        [str(compiler), "compile-mli", *compile_flags, *cmi_prefix, str(mli)],
        [str(compiler), "compile", *compile_flags, "-I", str(val_dir),
         *cmi_prefix, "--mod", str(ml), "-o", str(ssa)],
        [str(qbe), "-t", qbe_target, "-o", str(asm), str(ssa)],
        [str(compiler), "bindgen", *compile_flags, str(mli), "-o", str(header), "--shim", str(shim)],
        ["cc", "-std=c99", "-O2", "-g", "-Wall", "-Wextra", "-Werror", f"-I{val_dir}",
         str(ROOT / "tests/bindgen_host.c"), str(shim), str(asm), str(stdlib_a), str(rt_a),
         "-lm", "-o", str(host)],
    ]) or not check_output(runner, host, "bindgen_host"):
        return False

    asan_rt = BUILD / "asan/rt/libocamlrt.a"
    asan = asan_rt.is_file()
    if asan:
        for name in ("closures", "exn"):
            exe = val_dir / f"asan_{name}"
            if not check_commands(runner, [[
                "cc", "-std=c99", "-fsanitize=address,undefined", "-fno-sanitize-recover=all",
                str(val_dir / f"{name}.s"), str(stdlib_a), str(asan_rt), "-lm", "-pthread",
                "-o", str(exe),
            ]]) or not check_output(runner, exe, name):
                return False

    suffix = " + ASan/UBSan" if asan else ""
    print(f"[validate] PASS Stage-2 examples and bindgen{suffix}", flush=True)
    return True


def write_depfile(depfile: Path, src_dir: Path) -> None:
    inputs = [
        *stdlib_compat.source_dependencies(VENDOR_STDLIB, OVERLAY),
        *(src_dir / "compiler-libs").iterdir(),
        *[ROOT / "examples" / f"{name}.ml" for name in EXAMPLES],
        *[ROOT / "examples" / name for name in (*MULTI_MODULE, "bindgen_lib.ml", "bindgen_lib.mli")],
        *[ROOT / "tests" / f"{name}.expected" for name in (*EXAMPLES, "mod_main", "bindgen_host")],
        ROOT / "tests/bindgen_host.c",
        BUILD / "asan/rt/libocamlrt.a",
    ]
    deps = " ".join(str(path.relative_to(ROOT)) for path in inputs if path.is_file() or path.is_dir())
    output = (BOOT / "verified").relative_to(ROOT)
    depfile.write_text(f"{output}: {deps}\n", encoding="utf-8")


def main() -> int:
    parser = argparse.ArgumentParser(description="Self-hosted bootstrap runner for ocamlcc.")
    stage_names = ("stage1", "stage2", "stage3")
    parser.add_argument("--stage", choices=("fetch", *stage_names, "verify", "all"), default="all")
    parser.add_argument("--tarball", type=Path)
    parser.add_argument("--reuse-stage1-stdlib", action="store_true")
    parser.add_argument("--stop-on-error", action="store_true")
    parser.add_argument("--only-compiler-libs", action="store_true")
    parser.add_argument("--timeout", type=int, default=180)
    parser.add_argument("--depfile", type=Path)
    args = parser.parse_args()

    qbe = BUILD / "qbe/qbe"
    runtime = BUILD / "rt/libocamlrt.a"
    compiler = BUILD / "bin/occ"
    src_dir = BOOT / "src"
    stamp = BOOT / "verified"
    if args.stage in ("stage2", "stage3", "all"):
        stamp.unlink(missing_ok=True)
    manifest = ensure_fetched(src_dir, args.tarball)
    if args.stage == "fetch":
        return 0

    requested = stage_names if args.stage == "all" else (args.stage,)
    stages = [BOOT / name for name in stage_names]
    stage2_dir, stage3_dir = stages[1:]
    qbe_target = stdlib_compat.detect_host_qbe_target()

    if args.stage != "verify":
        sources = BOOT / "compiler-sources"
        required = (compiler, qbe, runtime, sources) if not args.only_compiler_libs else (compiler, qbe, runtime)
        for path in required:
            if not path.is_file():
                print(f"error: missing build artifact {path} (run ninja first)", file=sys.stderr)
                return 1
        compiler_sources = list(map(Path, sources.read_text().splitlines())) if not args.only_compiler_libs else []
        build_dirs = [compiler.parent, *stages]
        previous_stage = None
        for name in requested:
            index = stage_names.index(name)
            stage_dir = stages[index]
            compiler = build_dirs[index] / "occ"
            if not compiler.is_file():
                print(f"error: prerequisite compiler missing at {compiler}", file=sys.stderr)
                return 1
            reuse_stdlib = BUILD / "stdlib" if index == 0 and args.reuse_stage1_stdlib else None
            ok, _, binary = build_stage(
                name, compiler, qbe, qbe_target, runtime, src_dir, manifest, stage_dir,
                args.timeout, compiler_sources, reuse_stdlib=reuse_stdlib,
                previous_stage=previous_stage, stop_on_error=args.stop_on_error,
                only_compiler_libs=args.only_compiler_libs,
            )
            if not ok or (binary is not None and not smoke_test_compiler(
                    binary, stage_dir, qbe, qbe_target, args.timeout)):
                return 1
            previous_stage = None if reuse_stdlib is not None else stage_dir
        if args.stage != "all":
            return 0

    # Both Stage 2 and Stage 3 were compiled with ocamlcc's evaluation order.
    if not all((path / "occ").is_file() for path in (stage2_dir, stage3_dir)):
        print("error: Stage 2 and Stage 3 compiler binaries are required for verification", file=sys.stderr)
        return 1
    fixed_point, _ = verify_fixed_point(stage2_dir, stage3_dir)
    if not fixed_point or not validate_stage2(stage2_dir, stage3_dir, qbe, qbe_target, args.timeout):
        return 1

    if args.depfile is not None:
        write_depfile(args.depfile, src_dir)
        stamp.touch()
    print("\n=== BOOTSTRAP COMPLETE: Stage 2 == Stage 3 FIXED POINT VERIFIED ===", flush=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
