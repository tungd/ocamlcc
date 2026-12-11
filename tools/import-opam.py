#!/usr/bin/env python3
"""Turn an opam package and a native source layout into an ocpkg snapshot and lock."""

import argparse
from dataclasses import dataclass, field
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shlex
import shutil
import subprocess
import sys
import tarfile
import tempfile

import opam_metadata as opam
from package_source import render_recipe, tree_hash


REPO = Path(__file__).resolve().parents[1]
PACKAGE = re.compile(r"[a-zA-Z0-9_-]+(?:\.[a-zA-Z0-9_-]+)*\Z")
BUILD_TOOLS = {"dune", "ocamlbuild", "ocamlfind"}
INPUT_SUFFIXES = {".ml", ".mli", ".c", ".h"}


def quote(value):
    return json.dumps(str(value), ensure_ascii=False)


def relative(text):
    path = Path(text)
    if not text or path.is_absolute() or ".." in path.parts or any(c in text for c in "\\:\n\r\0"):
        raise opam.ImportError(f"invalid relative path {text!r}")
    return path


@dataclass
class Recipe:
    version: str
    rows: list[str]
    dependencies: list[str] = field(default_factory=list)
    local: Path | None = None

    def at(self, local):
        if local is None:
            return self.rows
        return [f"  local {quote(local)}" if line.split()[:1] == ["local"] else line
                for line in self.rows]


class Catalog:
    def __init__(self, path):
        self.recipes = {}
        current = None
        for line in path.read_text().splitlines():
            tokens = shlex.split(line, comments=True)
            if not tokens or tokens[0] == "schema":
                continue
            match tokens:
                case ["pkg", name, version]:
                    if name in self.recipes:
                        raise opam.ImportError(f"{path}: multiple catalog pins for {name}")
                    current = self.recipes[name] = Recipe(version, [line])
                    continue
                case ["dep" | "preprocess", name, *_] if current is not None:
                    current.dependencies.append(name)
                case ["local", directory] if current is not None:
                    current.local = relative(directory)
            if current is None:
                raise opam.ImportError(f"{path}: directive outside a recipe: {line.strip()}")
            current.rows.append(line)

    def closure(self, direct):
        found = set()

        def visit(name, path):
            if name in path:
                raise opam.ImportError("catalog dependency cycle: " + " -> ".join([*path, name]))
            if name in found:
                return
            if name not in self.recipes:
                raise opam.ImportError(f"missing catalog recipe for {name}")
            for dep in self.recipes[name].dependencies:
                visit(dep, [*path, name])
            found.add(name)

        for name in sorted(direct):
            visit(name, [])
        return sorted(found)


def choose_dependencies(fields, env, catalog):
    def select(item):
        name = item.name
        if name in BUILD_TOOLS:
            return [frozenset()], []
        recipe = catalog.recipes.get(name)
        selected = env["ocaml-version"] if name == "ocaml" else recipe and recipe.version
        constraint = f" {{{item.written}}}" if item.written else ""
        if selected is None:
            return [], [f"{name}{constraint}: missing from the catalog"]
        if opam.evaluate(item, env, selected) is not True:
            return [], [f"{name}{constraint}: selected version is {selected}"]
        return [frozenset() if name == "ocaml" else frozenset([name])], []

    expressions = opam.items(fields["depends"])
    conflicts = list(opam.flat_items(opam.items(fields["conflicts"])))
    optional = list(opam.flat_items(opam.items(fields["depopts"])))
    choices, failures = opam.all_choices(expressions, env, select)
    for direct in choices:
        try:
            closure = catalog.closure(direct)
        except opam.ImportError as error:
            failures.append(str(error))
            continue
        selected = {name: catalog.recipes[name].version for name in closure}
        selected["ocaml"] = env["ocaml-version"]
        found = [
            f"selected {item.name}@{selected[item.name]} conflicts with "
            + (f"{{{item.written}}}" if item.written else "this package")
            for item in conflicts
            if item.name in selected and opam.evaluate(item, env, selected[item.name]) is True
        ]
        if not found:
            enabled = {item.name for item in optional
                       if item.name in closure and opam.evaluate(item, env, selected[item.name]) is True}
            return sorted(direct | enabled), closure
        failures.extend(found)
    raise opam.ImportError("dependency conflict: " + "; ".join(dict.fromkeys(failures)))


def check_checksum(path, checksum):
    algorithm, separator, expected = checksum.partition("=")
    if not separator or algorithm not in {"md5", "sha256", "sha512"}:
        raise opam.ImportError(f"{path.name}: unsupported checksum {checksum!r}")
    with path.open("rb") as stream:
        actual = hashlib.file_digest(stream, algorithm).hexdigest()
    if actual != expected:
        raise opam.ImportError(f"{path.name}: {algorithm} checksum mismatch (expected {expected}, got {actual})")


def extract_archive(archive, destination):
    destination.mkdir()
    with tarfile.open(archive) as tar:
        members, roots, seen, size = [], set(), set(), 0
        for member in tar:
            path = relative(member.name)
            if not path.parts or path in seen or not (member.isfile() or member.isdir()):
                raise opam.ImportError(f"{archive.name}: unsupported or duplicate member {member.name!r}")
            seen.add(path)
            roots.add(path.parts[0])
            size += member.size
            if size > 256 * 1024 * 1024:
                raise opam.ImportError(f"{archive.name}: unpacked archive exceeds 256 MiB")
            members.append(member)
        if len(roots) != 1:
            raise opam.ImportError(f"{archive.name}: expected one archive root")
        archive_root = roots.pop()
        tar.extractall(destination, members=members, filter="data")
    source = destination / archive_root
    if not source.is_dir():
        raise opam.ImportError(f"{archive.name}: archive root is not a directory")
    return source


def extra_files(source, patch_dir, text):
    def extra(parser):
        parser.expect("[")
        name, checksum = parser.quoted(), parser.quoted()
        parser.expect("]")
        return relative(name), checksum

    parser = opam.Parser(text)
    for path, checksum in parser.sequence(lambda: extra(parser)):
        original = patch_dir / path
        if not original.is_file():
            raise opam.ImportError(f"missing opam extra file {original}")
        check_checksum(original, checksum)
        target = source / path
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(original, target)


def apply_patches(source, patch_dir, expressions, env):
    records = []
    for item in opam.flat_items(expressions):
        active = opam.evaluate(item, env)
        if active is False:
            continue
        if active is not True:
            raise opam.ImportError(f"{item.name}: patch filter does not select a target")
        path = relative(item.name)
        options = [patch_dir / path, source / path]
        patch = next((file for file in options if file.is_file()), None)
        if patch is None:
            raise opam.ImportError(f"missing opam patch {item.name!r} in {patch_dir} or the source")
        content = patch.read_bytes()
        result = subprocess.run(
            ["git", "apply", "-p1"], cwd=source, input=content, capture_output=True, timeout=30,
            env={**os.environ, "GIT_CEILING_DIRECTORIES": str(source.parent)},
        )
        if result.returncode:
            raise opam.ImportError(f"patch {item.name}: {result.stderr.decode(errors='replace').strip()}")
        records.append((item.name, content))
    return records


def source_files(source, dirs, modules):
    selected = {}

    def add(name, disk):
        if disk in selected.values() and selected.get(name) == disk:
            return
        if name in selected:
            raise opam.ImportError(f"duplicate staged input {name}: {selected[name]} and {disk}")
        if not (source / disk).is_file():
            raise opam.ImportError(f"missing compilation input: {disk}")
        selected[name] = disk

    for dirname in dirs:
        directory = source / relative(dirname)
        if not directory.is_dir():
            raise opam.ImportError(f"missing source directory: {dirname}")
        for file in sorted(directory.rglob("*")):
            disk = file.relative_to(source)
            if file.is_file() and file.suffix in INPUT_SUFFIXES:
                name = Path(file.name) if file.suffix in {".ml", ".mli"} else disk
                add(name, disk)
    for spec in modules:
        target, sep, disk = spec.partition("<=")
        disk = relative(disk if sep else target)
        add(relative(target) if sep else Path(disk.name), disk)
    if not selected:
        raise opam.ImportError("no compilation inputs; select --source-dir or --module")
    return [(quote(name), quote(disk)) for name, disk in sorted(selected.items())]


def options():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("opam", type=Path)
    parser.add_argument("--name", help="package name if the .opam file omits it")
    parser.add_argument("--version", help="package version if the .opam file omits it")
    parser.add_argument("--catalog", type=Path, default=REPO / "packages/snapshots/default.snap")
    parser.add_argument("--catalog-root", type=Path, help="base directory for the catalog's local recipes")
    parser.add_argument("--output", type=Path, required=True, help="new snapshot and lock directory")
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("--archive", type=Path, help="an upstream tar archive")
    source.add_argument("--source", type=Path, help="an unpacked upstream source directory")
    parser.add_argument("--patch-dir", type=Path, help="opam metadata files directory (default: sibling files/)")
    parser.add_argument("--source-dir", action="append", default=[], help="discover .ml/.mli/.c/.h below DIR")
    parser.add_argument("--module", action="append", default=[], help="compilation input, [staged<=]source")
    parser.add_argument("--wrapped", default="false")
    parser.add_argument("--export", action="append", default=[])
    parser.add_argument("--cflag", action="append", default=[])
    parser.add_argument("--ldflag", action="append", default=[])
    parser.add_argument("--c-include", action="append", default=[])
    parser.add_argument("--pkg-config", action="append", default=[], metavar='"NAME [OP VERSION]"')
    parser.add_argument("--ocaml-version", default="5.5.0")
    parser.add_argument("--var", action="append", default=[], metavar="NAME=VALUE")
    parser.add_argument("--ocpkg", type=Path, default=REPO / "build/bin/ocpkg")
    return parser.parse_args()


def environment(args, name, version):
    machine = platform.machine()
    arch = "arm64" if machine == "aarch64" else machine
    host = {"darwin": "macos", "win32": "win32"}.get(sys.platform, sys.platform)
    values = {
        "name": name, "version": version, "ocaml-version": args.ocaml_version, "ocaml:version": args.ocaml_version,
        "os": host, "arch": arch, "build": True, "post": True,
        "with-test": False, "with-doc": False, "dev": False,
    }
    for definition in args.var:
        key, sep, value = definition.partition("=")
        if not key or not sep:
            raise opam.ImportError(f"expected --var NAME=VALUE, got {definition!r}")
        values[key] = {"true": True, "false": False}.get(value, value)
    return values


def identity(option, field_value, default, label):
    found = opam.strings(field_value)
    if option and found and option != found[0]:
        raise opam.ImportError(f"--{label} {option!r} conflicts with opam {label} {found[0]!r}")
    result = option or (found[0] if found else default)
    if not result:
        raise opam.ImportError(f"missing opam {label}; provide --{label}")
    return result


def prepare_source(args, fields, env, bundle, name):
    patch_dir = (args.patch_dir or args.opam.parent / "files").resolve()
    url = opam.strings(fields["url.src"])
    checksums = opam.strings(fields["url.checksum"])
    if args.archive:
        for checksum in checksums:
            check_checksum(args.archive, checksum)
        source = extract_archive(args.archive, bundle / ".extract")
    else:
        source = args.source.resolve()
        if not source.is_dir() or args.output.resolve().is_relative_to(source):
            raise opam.ImportError("the unpacked source must be a directory outside the output")
        tree_hash(source)
    patches = opam.items(fields["patches"])
    needs_local = (not args.archive or not url or not url[0].startswith("https://")
                   or bool(fields["extra-files"])
                   or any(opam.evaluate(patch, env) is not False for patch in opam.flat_items(patches)))
    archive_sha256 = None
    if args.archive:
        with args.archive.open("rb") as stream:
            archive_sha256 = hashlib.file_digest(stream, "sha256").hexdigest()
    if needs_local:
        port_path = Path("ports") / name
        port = bundle / port_path
        if port.exists():
            raise opam.ImportError(f"local catalog path collides with imported {port_path}")
        shutil.copytree(source, port)
        source = port
        recipe_fields = [("local", quote(port_path))]
        extra_files(source, patch_dir, fields["extra-files"])
        applied = apply_patches(source, patch_dir, patches, env)
        metadata_dir = source / ".opam-import"
    else:
        recipe_fields = [("url", quote(url[0])), ("sha256", archive_sha256), ("root", quote(source.name))]
        applied = []
        metadata_dir = bundle / "opam-metadata"
    metadata_dir.mkdir()
    shutil.copyfile(args.opam, metadata_dir / "source.opam")
    patch_records = []
    for index, (path, data) in enumerate(applied, 1):
        filename = f"{index}.patch"
        (metadata_dir / filename).write_bytes(data)
        patch_records.append({"name": path, "file": filename, "sha256": hashlib.sha256(data).hexdigest()})
    (metadata_dir / "metadata.json").write_text(json.dumps({
        "opam": fields, "variables": env, "archive_sha256": archive_sha256, "patches": patch_records,
    }, indent=2, sort_keys=True) + "\n")
    return source, recipe_fields


def import_package(args):
    output = args.output.resolve()
    if output.exists():
        raise opam.ImportError(f"output already exists: {output}")
    args.opam = args.opam.resolve()
    fields = opam.read(args.opam)
    name = identity(args.name, fields["name"], args.opam.stem if args.opam.name != "opam" else None, "name")
    version = identity(args.version, fields["version"], None, "version")
    if not PACKAGE.fullmatch(name) or any(c.isspace() for c in version):
        raise opam.ImportError(f"invalid ocpkg package pin: {name}@{version}")
    for field_name in ("substs", "pin-depends", "conflict-class"):
        if fields[field_name]:
            raise opam.ImportError(f"{name}@{version}: {field_name} requires a curated recipe")
    env = environment(args, name, version)
    available = opam.Parser(fields["available"])
    for condition in available.sequence(lambda: available.logic(available.predicate)):
        if opam.filter_value(condition, env) is not True:
            raise opam.ImportError(f"{name}@{version}: the opam available filter is false for this target")
    catalog = Catalog(args.catalog)
    catalog_root = args.catalog_root or (args.catalog.parent.parent if args.catalog.parent.name == "snapshots"
                                         else args.catalog.parent)
    if name in catalog.recipes:
        raise opam.ImportError(f"catalog already pins {name}@{catalog.recipes[name].version}; remove that selection first")
    direct, closure = choose_dependencies(fields, env, catalog)
    license_names = opam.strings(fields["license"])
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=output.parent, prefix=".opam-import-") as temporary:
        bundle = Path(temporary) / "bundle"
        bundle.mkdir()
        relocated = {}
        for dep in closure:
            path = catalog.recipes[dep].local
            if path is not None:
                upstream = catalog_root / path
                tree_hash(upstream)
                local = relocated[dep] = Path("catalog-ports") / dep
                shutil.copytree(upstream, bundle / local)
        source, recipe = prepare_source(args, fields, env, bundle, name)
        recipe += [("tree", tree_hash(source)), ("wrapped", args.wrapped)]
        recipe += [("dep", dep) for dep in direct]
        if license_names:
            recipe.append(("license", quote(", ".join(license_names))))
        recipe.extend(("export", value) for value in args.export)
        for flag, values in (("cflag", args.cflag), ("ldflag", args.ldflag), ("c_include", args.c_include)):
            recipe.extend((flag, quote(value)) for value in values)
        recipe.extend(("pkg_config", " ".join(quote(token) for token in shlex.split(value)))
                      for value in args.pkg_config)
        files = source_files(source, args.source_dir, args.module)
        contents = ["schema 1\n"]
        contents.extend("\n".join(catalog.recipes[dep].at(relocated.get(dep))) + "\n" for dep in closure)
        contents.append(render_recipe(name, version, recipe, files))
        (bundle / "import.snap").write_text("\n".join(contents))
        (bundle / "ocpkg.mod").write_text(
            f"module imported\nkind static\nsnapshot import.snap\nrequire {name} {quote(version)}\n")
        result = subprocess.run([args.ocpkg.resolve(), "tidy"], cwd=bundle,
                                capture_output=True, text=True, timeout=120)
        if result.returncode:
            raise opam.ImportError(result.stderr.strip() or "ocpkg tidy failed")
        shutil.rmtree(bundle / ".ocpkg")
        shutil.rmtree(bundle / ".extract", ignore_errors=True)
        output.mkdir()
        try:
            bundle.rename(output)
        except OSError:
            output.rmdir()
            raise
    print(output / "ocpkg.lock")


if __name__ == "__main__":
    try:
        import_package(options())
    except (opam.ImportError, OSError, ValueError, tarfile.TarError, subprocess.TimeoutExpired) as error:
        sys.exit(f"import-opam: {error}")
