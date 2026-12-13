#!/usr/bin/env python3
"""Build ocpkg with the stage-2 compiler and the ARC Unix port."""

import subprocess
import sys
import tempfile
from pathlib import Path

from bootstrap import ARC_UNIX, ROOT, detect_zstd_flags


def main(stage: Path, version_source: Path) -> None:
    stage = stage.resolve()
    runtime = ROOT / "runtime"
    curl = subprocess.check_output(["sh", ROOT / "tools/curl-link-flags.sh"], text=True).splitlines()[1::2]
    _, zstd = detect_zstd_flags()
    # Ninja tracks the inputs. A new Stage 2 compiler invalidates every unit cache key.
    args = [
        stage / "occ", "build", "--no-cache",
        "--stdlib-dir", stage / "stdlib", "-I", stage / "compiler-libs",
        "--cflags", "-I" + str(runtime), "--cflags", "-DOCAMLCC_CAML_ALLOC",
    ]
    for flag in curl + zstd:
        args.extend(["--ldflags", flag])
    # The package planner compiles OCaml units in-process and uses the same
    # parser and code generator as the compiler executable.
    if sys.platform == "darwin":
        args.extend(["--ldflags", "-Wl,-stack_size,0x4000000"])
    args.extend([ARC_UNIX / "unix.mli", ARC_UNIX / "unix.ml", ARC_UNIX / "unix_stubs.c"])
    args.extend(sorted((ROOT / "lib").glob("*.mli")))
    args.extend(sorted((ROOT / "lib").glob("*.ml")))
    args.extend([
        stage / "ocamlcc_objs/bigarray_header.ml", version_source,
        ROOT / "bin/ocpkg_main.ml", ROOT / "bin/ocpkg_curl.c",
        stage / "compiler-libs/libocamlcommon.a",
        stage / "compiler_stubs.o", stage / "digest_stat.o",
        stage / "sha256_stub.o", stage / "qbe_embed_stub.o",
        stage / "compile_profile_stub.o",
        ROOT / "build/qbe/libqbe.a",
    ])
    with tempfile.TemporaryDirectory(prefix="ocpkg-link-", dir=stage) as temporary:
        output = Path(temporary) / "ocpkg"
        subprocess.run([*args, "-o", output], cwd=ROOT, check=True)
        output.replace(stage / "ocpkg")


if __name__ == "__main__":
    main(Path(sys.argv[1]), Path(sys.argv[2]).resolve())
