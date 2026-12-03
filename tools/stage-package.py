#!/usr/bin/env python3
"""Stage a package source tree and print its ocpkg snapshot recipe.

Computes the compatible SHA-256 tree codec digest over a source root and
emits a snapshot stanza skeleton (mirroring tools/stage-zarith.py). The
file mappings default to basename <= relative path; unit names follow the
staged basename.
"""

import argparse
import sys
from pathlib import Path

from package_source import render_recipe, tree_hash


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("--root", required=True, type=Path)
    parser.add_argument("--name", required=True)
    parser.add_argument("--version", required=True)
    parser.add_argument("--url")
    parser.add_argument("--archive-sha256")
    parser.add_argument("--archive-root", help="top-level directory inside the archive")
    parser.add_argument("--local", help="port path relative to the snapshot")
    parser.add_argument("--module", action="append", default=[],
                        help="compilation input, [staged<=]source relative to root")
    parser.add_argument("--export", action="append", default=[])
    parser.add_argument("--dep", action="append", default=[])
    parser.add_argument("--wrapped", help="wrapping module name")
    parser.add_argument("--cflag", action="append", default=[])
    parser.add_argument("--ldflag", action="append", default=[])
    parser.add_argument("--license")
    args = parser.parse_args()

    root = args.root
    if not root.is_dir():
        raise SystemExit(f"stage-package: not a directory: {root}")

    if args.local:
        fields = [("local", args.local)]
    else:
        if not args.url or not args.archive_sha256:
            raise SystemExit("stage-package: --url and --archive-sha256 (or --local) required")
        fields = [("url", args.url), ("sha256", args.archive_sha256)]
        if args.archive_root:
            fields.append(("root", args.archive_root))
    fields.append(("tree", tree_hash(root)))
    fields.extend(("dep", name) for name in args.dep)
    fields.append(("wrapped", args.wrapped or "false"))
    if args.license:
        fields.append(("license", f'"{args.license}"'))
    fields.extend(("export", name) for name in args.export)
    files = []
    for spec in args.module:
        staged, sep, source = spec.partition("<=")
        files.append((staged, source) if sep else (Path(staged).name, staged))
    flags = [(kind, flag) for kind in ("cflag", "ldflag") for flag in getattr(args, kind)]
    sys.stdout.write(render_recipe(args.name, args.version, fields, files, flags))


if __name__ == "__main__":
    main()
