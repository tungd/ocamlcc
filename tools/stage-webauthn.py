#!/usr/bin/env python3
"""Stage the pinned WebAuthn dependency overlay for an ocpkg workspace."""

import argparse
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
from tempfile import TemporaryDirectory


TOOLCHAIN = Path(__file__).resolve().parent.parent
tree_hash = runpy.run_path(str(TOOLCHAIN / "tools/stage-package.py"))["tree_hash"]


def copy(source, target):
    target.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(source, target)


def host_tool(*args, cwd: Path | None = None, **options):
    return subprocess.run(["opam", "exec", "--", *args], cwd=cwd, check=True, **options)


def recipe(project, directory, package, version, *, exports, dependencies=(), wrap="false"):
    lines = [f"pkg {package} {version}", f"  local {directory.relative_to(project)}",
             f"  tree {tree_hash(directory)}", f"  wrapped {wrap}"]
    lines.extend(f"  export {module}" for module in exports)
    lines.extend(f"  dep {dep}" for dep in dependencies)
    for path in sorted(directory.iterdir()):
        if path.suffix in (".ml", ".mli", ".c", ".h"):
            lines.append(f"  file {path.name} <= {path.name}")
    return "\n".join(lines) + "\n"


def yojson(project: Path, raw: Path) -> str:
    output = project / "webauthn-ports/yojson"
    inputs = raw / "lib"
    with TemporaryDirectory(dir=project) as work:
        stage = Path(work)
        copy(inputs / "mucppo/mucppo.ml", stage / "mucppo.ml")
        host_tool("ocamlc", "-o", stage / "mucppo", "mucppo.ml", cwd=stage)
        for path in inputs.glob("*.ml*"):
            copy(path, stage / path.name)
        for unit in ("read", "lexer_utils"):
            target = stage / f"{unit}.ml"
            host_tool("ocamllex", "-q", "-o", target.name, f"{unit}.mll", cwd=stage)
        copy(stage / "lexer_utils.ml", output / "lexer_utils.ml")
        for unit in ("t", "basic", "safe", "raw"):
            for extension in ("ml", "mli"):
                target = stage / f"{unit}.{extension}"
                subprocess.run([stage / "mucppo", f"{unit}.cppo.{extension}", "-o", target.name],
                               cwd=stage, check=True)
                copy(target, output / target.name)
    for name in ("yojson.ml", "yojson.mli", "common.ml", "common.mli", "codec.ml", "codec.mli"):
        copy(inputs / name, output / name)
    (output / "read.ml").unlink(missing_ok=True)
    return recipe(project, output, "yojson", "3.0.0", exports=("Yojson",), wrap="Yojson")


def endian(project: Path, raw: Path) -> str:
    output = project / "webauthn-ports/ocplib-endian"
    version = host_tool("ocamlc", "-version", stdout=subprocess.PIPE, text=True).stdout.strip()
    with TemporaryDirectory(dir=project) as work:
        stage = Path(work)
        for path in (raw / "src").glob("*.ml*"):
            copy(path, stage / path.name)
        host_tool("cppo", "common_401.cppo.ml", "-o", "common_401.ml", cwd=stage)
        for unit in ("endianString", "endianBytes"):
            for extension in ("ml", "mli"):
                flags = ["-V", f"OCAML:{version}"] if extension == "ml" else []
                target = f"{unit}.{extension}"
                host_tool("cppo", *flags, f"{unit}.cppo.{extension}", "-o", target, cwd=stage)
                copy(stage / target, output / target)
    return recipe(project, output, "ocplib-endian", "1.2",
                  exports=("EndianString", "EndianBytes"))


def webauthn(project: Path, raw: Path) -> str:
    output = project / "webauthn-ports/webauthn"
    output.mkdir(parents=True, exist_ok=True)
    with TemporaryDirectory(dir=project) as work:
        stage = Path(work)
        (stage / "driver.ml").write_text("let () = Ppxlib.Driver.standalone ()\n")
        host_tool("ocamlfind", "ocamlopt", "-predicates", "ppx_driver",
                  "-package", "ppx_deriving_yojson", "-linkpkg", "-linkall",
                  "-o", "driver", "driver.ml", cwd=stage)
        for extension, mode in (("ml", "-impl"), ("mli", "-intf")):
            source = f"webauthn.{extension}"
            # Warning attributes keep the generated source parseable as text.
            subprocess.run([stage / "driver", "-deriving-disable-w32-method", "attribute",
                            mode, raw / "src" / source, "-o", source],
                           cwd=stage, check=True)
            copy(stage / source, output / source)
    return recipe(project, output, "webauthn", "0.2.0", exports=("Webauthn",),
                  dependencies=("mirage-crypto-rng", "mirage-crypto-ec", "base64", "cbor",
                                "x509", "yojson", "ppx_deriving_yojson"))



def stage_zarith(project, raw):
    with TemporaryDirectory(dir=project) as temporary:
        output = Path("webauthn-ports/zarith")
        recipe = subprocess.check_output(
            [sys.executable, TOOLCHAIN / "tools/stage-zarith.py", raw, output],
            cwd=temporary, text=True,
        )
        for source in (Path(temporary) / output).iterdir():
            copy(source, project / output / source.name)
    return recipe


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("ocpkg", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()

    packaging = TOOLCHAIN / "packages/webauthn"
    workspace = args.output.resolve().parent
    project = workspace / "webauthn-sources"
    copy(packaging / "sources.mod", project / "ocpkg.mod")
    copy(packaging / "sources.snap", project / "ocpkg.snap")
    ocpkg = args.ocpkg.resolve()
    for command in ("tidy", "vendor"):
        subprocess.run([ocpkg, command], cwd=project, check=True)
    vendor = project / "vendor"
    snapshot = [
        (packaging / "packages.snap").read_text(),
        yojson(workspace, vendor / "yojson-source"),
        endian(workspace, vendor / "ocplib-endian-source"),
        webauthn(workspace, vendor / "webauthn-source"),
        stage_zarith(workspace, vendor / "zarith-source"),
    ]
    args.output.write_text("\n".join(snapshot))


if __name__ == "__main__":
    main()
