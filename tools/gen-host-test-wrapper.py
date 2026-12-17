#!/usr/bin/env python3
"""Generate module wrappers and an isolated dispatch runner for host tests."""

import sys
from pathlib import Path


def unit_module_name(stem: str) -> str:
    return stem[0].upper() + stem[1:] + "_unit"


def write_if_changed(path: Path, contents: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    if path.exists() and path.read_text() == contents:
        return
    tmp = path.with_suffix(path.suffix + ".tmp")
    tmp.write_text(contents)
    tmp.replace(path)


def cmd_wrap(src: Path, dst: Path) -> None:
    body = src.read_text()
    if body and not body.endswith("\n"):
        body += "\n"
    src_str = str(src).replace("\\", "\\\\").replace('"', '\\"')
    contents = (
        "let run () =\n"
        "  let module Test = struct\n"
        f'# 1 "{src_str}"\n'
        f"{body}"
        "  end in\n"
        "  ()\n"
    )
    write_if_changed(dst, contents)


def cmd_runner(dst: Path, stems: list[str]) -> None:
    lines = [
        "let () =",
        "  if Array.length Sys.argv = 2 && Sys.argv.(1) = \"--list\" then begin",
    ]
    for stem in stems:
        lines.append(f'    print_endline "{stem}";')
    lines.extend([
        "    exit 0",
        "  end;",
        '  match Sys.getenv_opt "OCAMLCC_HOST_TEST" with',
    ])
    for stem in stems:
        mod = unit_module_name(stem)
        lines.append(f'  | Some "{stem}" -> {mod}.run ()')
    lines.extend([
        '  | Some name ->',
        '      prerr_endline ("runner: unknown host test: " ^ name);',
        '      exit 2',
        '  | None ->',
        '      prerr_endline "runner: OCAMLCC_HOST_TEST is not set";',
        '      exit 2',
        "",
    ])
    write_if_changed(dst, "\n".join(lines))


def main() -> int:
    if len(sys.argv) < 2:
        print("usage: gen-host-test-wrapper.py <wrap|runner> ...", file=sys.stderr)
        return 2
    mode = sys.argv[1]
    if mode == "wrap" and len(sys.argv) == 4:
        cmd_wrap(Path(sys.argv[2]), Path(sys.argv[3]))
        return 0
    if mode == "runner" and len(sys.argv) >= 4:
        cmd_runner(Path(sys.argv[2]), sys.argv[3:])
        return 0
    print("invalid arguments", file=sys.stderr)
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
