"""Shared tree digest and recipe rendering for package source staging."""

import hashlib
import json
from pathlib import Path


def tree_hash(root: Path) -> str:
    rows = []

    def walk(prefix: str, path: Path) -> None:
        for name in sorted(path.iterdir(), key=lambda p: p.name):
            rel = prefix + name.name
            stat = name.lstat()
            if name.is_dir() and not name.is_symlink():
                walk(rel + "/", name)
            elif name.is_file() and not name.is_symlink():
                digest = hashlib.sha256(name.read_bytes()).hexdigest()
                rows.append([rel, (stat.st_mode & 0o111) != 0, digest])
            else:
                raise SystemExit(f"stage-package: unsupported entry: {name}")

    walk("", root)
    return hashlib.sha256(json.dumps(rows, separators=(",", ":")).encode()).hexdigest()


def render_recipe(name, version, fields, files=(), flags=()):
    rows = [f"pkg {name} {version}", *(f"  {key} {value}" for key, value in fields)]
    rows.extend(f"  file {target} <= {source}" for target, source in files)
    rows.extend(f"  {kind} {flag}" for kind, flag in flags)
    return "\n".join(rows) + "\n"
