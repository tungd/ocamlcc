#!/usr/bin/env python3
"""Stage the pinned WebAuthn dependency overlay for an ocpkg workspace.

The consuming catalog supplies Yojson and the other standard OCamlCC ports.
"""

import argparse
from pathlib import Path
import shutil
import subprocess
import sys
from tempfile import TemporaryDirectory

from package_source import render_recipe, tree_hash


TOOLCHAIN = Path(__file__).resolve().parent.parent


def copy(source, target):
    target.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(source, target)


def host_tool(*args, cwd: Path | None = None, **options):
    return subprocess.run(["opam", "exec", "--", *args], cwd=cwd, check=True, **options)


def recipe(project, directory, package, version, *, exports, dependencies=()):
    fields = [("local", directory.relative_to(project)), ("tree", tree_hash(directory)), ("wrapped", "false")]
    fields.extend(("export", name) for name in exports)
    fields.extend(("dep", name) for name in dependencies)
    files = ((path.name, path.name) for path in sorted(directory.iterdir())
             if path.suffix in (".ml", ".mli", ".c", ".h"))
    return render_recipe(package, version, fields, files)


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
        endian(workspace, vendor / "ocplib-endian-source"),
        webauthn(workspace, vendor / "webauthn-source"),
        stage_zarith(workspace, vendor / "zarith-source"),
    ]
    args.output.write_text("\n".join(snapshot))


if __name__ == "__main__":
    main()
