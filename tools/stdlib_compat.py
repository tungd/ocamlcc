#!/usr/bin/env python3
"""
Stdlib compatibility builder & upstream testsuite runner for ocamlcc.

Resolves modules using a two-layer overlay:
  1. stdlib/overlay/          (ARC/PAL module overrides & extensions)
  2. vendor/ocaml-stdlib/src/ (pinned upstream OCaml stdlib sources)

Compiles all StdlibModules with ocamlcc + qbe + cc + ar, records per-module
pass/fail diagnostics across every stage, and runs standalone upstream
vendor/ocaml-stdlib/testsuite/tests/lib-* tests against the compiled stdlib.
"""

from __future__ import annotations

import argparse
import fnmatch
import json
import time
import os
import platform
import re
import shlex
import shutil
import subprocess
import sys
from dataclasses import asdict, dataclass
from enum import Enum
from pathlib import Path


def detect_host_qbe_target() -> str:
    sysname = platform.system().lower()
    mach = platform.machine().lower()
    if sysname == "darwin":
        if mach in ("arm64", "aarch64"):
            return "arm64_apple"
        return "amd64_sysv"
    if mach in ("arm64", "aarch64"):
        return "arm64"
    if mach in ("riscv64",):
        return "rv64"
    return "amd64_sysv"


def parse_stdlib_modules(stdlib_modules_path: Path) -> list[str]:
    text = stdlib_modules_path.read_text(encoding="utf-8")
    m = re.search(
        r"STDLIB_MODULE_BASENAMES\s*=\s*(.*?)(?:\n\S|\Z)", text, re.DOTALL
    )
    if not m:
        raise RuntimeError(f"Could not parse STDLIB_MODULE_BASENAMES from {stdlib_modules_path}")
    block = m.group(1)
    tokens: list[str] = []
    for raw_line in block.splitlines():
        line = raw_line.split("#", 1)[0].strip()
        if line.endswith("\\"):
            line = line[:-1].strip()
        if line:
            tokens.extend(line.split())
    return tokens


def unit_prefix(base: str) -> str:
    if base == "stdlib" or base == "std_exit" or base.startswith("camlinternal"):
        return base
    return "stdlib__" + base[0].upper() + base[1:]


def extract_first_error(stderr_text: str | None, stdout_text: str | None) -> str:
    combined = ((stderr_text or "") + "\n" + (stdout_text or "")).strip()
    lines = [ln.strip() for ln in combined.splitlines() if ln.strip()]
    if not lines:
        return "(no error output)"
    for ln in lines:
        if "Error:" in ln or "unsupported:" in ln:
            return ln[:220]
    for ln in lines:
        if "occ: error:" in ln or "ocamlcc: error:" in ln or "qbe:" in ln or "Undefined" in ln or "undefined" in ln:
            return ln[:220]
    return lines[0][:220]


class CommandRunner:
    def __init__(self, log_dir: Path | None = None, timeout: int = 30):
        self.log_dir = log_dir
        self.timeout = timeout
        self.counter = 0

    def run(
        self, cmd: list[str], cwd: Path | None = None, timeout: int | None = None,
        merge_stderr: bool = False,
    ) -> subprocess.CompletedProcess[str]:
        timeout = self.timeout if timeout is None else timeout
        started = time.monotonic()
        self.counter += 1
        try:
            result = subprocess.run(
                cmd, cwd=cwd, encoding="utf-8", errors="surrogateescape",
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT if merge_stderr else subprocess.PIPE,
                timeout=timeout,
            )
        except subprocess.TimeoutExpired as error:
            def decoded(value):
                return value.decode(errors="surrogateescape") if isinstance(value, bytes) else value or ""
            result = subprocess.CompletedProcess(cmd, 124, decoded(error.stdout),
                                                decoded(error.stderr) + f"\ntimeout ({timeout}s)")
        if self.log_dir is not None:
            self.log_dir.mkdir(parents=True, exist_ok=True)
            path = self.log_dir / f"{self.counter:05d}.log"
            path.write_text("$ " + shlex.join(cmd) + "\n" + (result.stdout or "") +
                            (result.stderr or ""), encoding="utf-8", errors="surrogateescape")
            row = dict(command=cmd, cwd=str(cwd), exit_code=result.returncode,
                       seconds=round(time.monotonic() - started, 4), log=str(path))
            with (self.log_dir / "commands.jsonl").open("a", encoding="utf-8") as receipt:
                receipt.write(json.dumps(row) + "\n")
        return result


_default_runner = CommandRunner()
run_cmd = _default_runner.run


@dataclass(kw_only=True)
class CompileResult:
    mli_ok: bool
    ml_ok: bool
    qbe_ok: bool
    as_ok: bool
    stage_failed: str
    error: str

    @classmethod
    def skipped(cls, error):
        return cls(mli_ok=error is None, ml_ok=False, qbe_ok=False, as_ok=False,
                   stage_failed="compile-mli" if error is not None else "", error=error or "")


@dataclass
class ModuleResult(CompileResult):
    base: str
    prefix: str
    source_layer: str


def floatarray_overrides():
    return {
        (name, f"caml_floatarray_{operation}"): f"CamlinternalBulkOps.floatarray_{operation}"
        for name, operation in (
            ("create", "create"), ("make", "make"), ("unsafe_fill", "fill"),
            ("unsafe_blit", "blit"), ("unsafe_sub", "sub"),
            ("append_prim", "append"), ("concat", "concat"),
        )
    }


def channel_overrides(direction, io, operations):
    cast = f"_ch_cast_{direction}"
    channel = f"{direction}_channel"
    def wrap(name, args):
        suffix = " " + args if args else ""
        return f"let {name} ch{suffix} = CamlinternalChannel.{name} ({cast} ch){suffix}"
    name = f"unsafe_{io}_bigarray"
    return {
        (name, f"caml_ml_{io}_bigarray"):
            f'external {cast} : t -> CamlinternalChannel.{channel} = "%identity"\n'
            + wrap(name, "buf ofs len"),
        **{(name, symbol): wrap(name, args) for name, symbol, args in operations},
    }


def channel_aliases():
    aliases = {
        "flush": ("flush", "flush"),
        "out_channels_list": ("out_channels_list", "out_channels_list"),
        "unsafe_output": ("output_bytes", "unsafe_output"),
        "unsafe_output_string": ("output", "unsafe_output_string"),
        "unsafe_input": ("input", "unsafe_input"),
        "input_scan_line": ("input_scan_line", "input_scan_line"),
    }
    large_files = {}
    for direction, io, close in (("in", "input", "close_in"), ("out", "output", "close_out_channel")):
        aliases.update({
            f"set_{direction}_channel_name": ("set_channel_name", "set_channel_name"),
            f"set_binary_mode_{direction}": ("set_binary_mode", "set_binary_mode"),
            close: ("close_channel", "close_channel"),
            f"{io}_char": (f"{io}_char", f"{io}_char"),
            f"{io}_byte": (f"{io}_char", f"{io}_byte"),
            f"{io}_binary_int": (f"{io}_int", f"{io}_int"),
        })
        large_files[f"{direction}_channel_length"] = "channel_size"
        for operation in ("seek", "pos"):
            large_files[f"{operation}_{direction}"] = f"{operation}_{direction}"
    return {
        **{(name, f"caml_ml_{prim}"): f"CamlinternalChannel.{target}"
           for name, (prim, target) in aliases.items()},
        **{(name, f"caml_ml_{prim}{width}"): f"CamlinternalChannel.{prim}{width}"
           for name, prim in large_files.items() for width in ("", "_64")},
    }


def system_aliases(bindings, *, prefix="caml_"):
    return {(name, prefix + symbol): f"CamlinternalSys.{target}" for name, symbol, target in bindings}


_NUMERIC_TYPES = ("int32", "int64", "nativeint")
_FORMAT_INT = {("format_int", "caml_format_int"): "CamlinternalIntFmt.format_int"}
_PRIMITIVES = "camlinternalPrimitives"
_EARLY_MODULES = (
    "camlinternalFormatBasics", _PRIMITIVES, "camlinternalIntFmt", "camlinternalSlice", "camlinternalBulkOps",
    "camlinternalChannel", "camlinternalMarshal", "camlinternalSys",
)
_NO_PERVASIVES = (*_EARLY_MODULES, "stdlib", "fiber")


# Redirect selected declarations from the pinned upstream stdlib.
# Each key identifies both the OCaml binding and its bytecode primitive.
# A module path aliases the implementation. Signature values keep the
# upstream type, and complete declarations handle adapters.
class Signature(Enum):
    KEEP = "keep"
    COMPACT = "compact"


_BYTES_SIGNATURES = {
    "unsafe_blit": "caml_blit_bytes",
    "unsafe_blit_string": "caml_blit_string",
    "unsafe_fill": "caml_fill_bytes",
}


_EXTERNAL_OVERRIDES: dict[str, dict[tuple[str, str], str | Signature]] = {
    "stdlib.mli": {
        ("int_of_string", "caml_int_of_string"): Signature.KEEP,
    },
    **{kind + ".mli": {("of_string", f"caml_{kind}_of_string"): Signature.KEEP} for kind in _NUMERIC_TYPES},
    "stdlib.ml": {
        ("register_named_value", "caml_register_named_value"): 'CamlinternalSys.register_named_value',
        **_FORMAT_INT,
        ("int_of_string", "caml_int_of_string"): 'CamlinternalIntFmt.parse_int',
        ("string_blit", "caml_blit_string"): 'CamlinternalBulkOps.blit_string',
        ("bytes_blit", "caml_blit_bytes"): 'CamlinternalBulkOps.blit_bytes',
        ("marshal_to_channel", "caml_output_value"): 'CamlinternalMarshal.to_channel',
        ("input_value", "caml_input_value"): 'CamlinternalMarshal.from_channel',
        **channel_aliases(),
        **{(f"open_descriptor_{direction}", f"caml_ml_open_descriptor_{direction}"):
               f"CamlinternalChannel.open_descriptor_{direction}" for direction in ("in", "out")},
    },
    "callback.ml": {
        ("register_named_value", "caml_register_named_value"): 'CamlinternalSys.register_named_value',
    },
    "lazy.ml": {
        ("get_raw_backtrace", "caml_get_exception_raw_backtrace"):
            'CamlinternalSys.get_exception_raw_backtrace',
    },
    "filename.ml": {
        ("temp_dir_name", "caml_sys_temp_dir_name"): 'CamlinternalSys.temp_dir_name',
    },
    "printexc.mli": {
        ("get_callstack", "caml_get_current_callstack"): Signature.KEEP,
    },
    "printexc.ml": system_aliases([
        ("get_raw_backtrace", "get_exception_raw_backtrace", "get_exception_raw_backtrace"),
        ("get_callstack", "get_current_callstack", "get_current_callstack"),
        ("get_debug_info_status", "ml_debug_info_status", "ml_debug_info_status"),
        *((f"get_{name}", name, name) for name in ("raw_backtrace_slot", "raw_backtrace_next_slot")),
        *((name, name, name) for name in (
            "convert_raw_backtrace_slot", "convert_raw_backtrace",
            "record_backtrace", "backtrace_status", "register_named_value")),
    ]),
    "sys.mli": {
        ("runtime_variant", "caml_runtime_variant"): Signature.KEEP,
        ("runtime_parameters", "caml_runtime_parameters"): Signature.KEEP,
        ("signal", "caml_install_signal_handler"):
            'val signal : signal -> signal_behavior -> signal_behavior',
    },
    "sys.ml": {
        **system_aliases([
            ("get_config", "get_config", "get_config"),
            ("get_executable_name", "executable_name", "get_executable_name"),
            ("get_proc_self_exe", "proc_self_exe", "get_proc_self_exe"),
            *((name, name, name) for name in ("io_buffer_size", "rev_convert_signal_number", "convert_signal_number")),
        ], prefix="caml_sys_"),
        **system_aliases([(name, name, name) for name in ("runtime_variant", "runtime_parameters")]),
        **system_aliases([(name, name, name) for name in ("enable_runtime_warnings", "runtime_warnings_enabled")],
                         prefix="caml_ml_"),
    },
    "marshal.mli": {
        ("to_bytes", "caml_output_value_to_bytes"): Signature.KEEP,
        ("to_string", "caml_output_value_to_string"): Signature.KEEP,
    },
    "marshal.ml": {
        ("to_channel", "caml_output_value"): 'CamlinternalMarshal.to_channel',
        ("to_bytes", "caml_output_value_to_bytes"): 'CamlinternalMarshal.to_bytes',
        ("to_string", "caml_output_value_to_string"): 'CamlinternalMarshal.to_string',
        ("to_buffer_unsafe", "caml_output_value_to_buffer"): 'CamlinternalMarshal.to_buffer_unsafe',
        ("from_channel", "caml_input_value"): 'CamlinternalMarshal.from_channel',
        ("from_bytes_unsafe", "caml_input_value_from_bytes"): 'CamlinternalMarshal.from_bytes_unsafe',
        ("data_size_unsafe", "caml_marshal_data_size"): 'CamlinternalMarshal.data_size_unsafe',
    },
    **{f"{name}.mli": {(binding, symbol): Signature.COMPACT
                       for binding, symbol in _BYTES_SIGNATURES.items()}
       for name in ("bytes", "bytesLabels")},
    **{f"{name}.mli": {("unsafe_blit", "caml_blit_string"): Signature.COMPACT}
       for name in ("string", "stringLabels")},
    **{base + ".mli": {("create_float", "caml_array_create_float"): Signature.KEEP,
                      ("create", "caml_floatarray_create"): Signature.KEEP}
       for base in ("array", "arrayLabels")},
    "bytes.ml": {
        ("unsafe_fill", "caml_fill_bytes"):
            'let unsafe_fill dst off len ch = CamlinternalBulkOps.fill_bytes dst off len ch',
        ("unsafe_blit", "caml_blit_bytes"):
            'let unsafe_blit src soff dst doff len = CamlinternalBulkOps.blit_bytes src soff dst doff len',
        ("unsafe_blit_string", "caml_blit_string"):
            'let unsafe_blit_string src soff dst doff len = CamlinternalBulkOps.blit_string src soff dst doff len',
        ("equal", "caml_bytes_equal"): 'CamlinternalBulkOps.bytes_equal',
    },
    "string.ml": {
        ("unsafe_blit", "caml_blit_string"):
            'let unsafe_blit src soff dst doff len = CamlinternalBulkOps.blit_string src soff dst doff len',
        ("seeded_hash", "caml_string_hash"): 'CamlinternalBulkOps.string_hash',
        ("equal", "caml_string_equal"): 'CamlinternalBulkOps.string_equal',
    },
    "array.ml": {
        ("unsafe_sub", "caml_array_sub"):
            'let[@inline] unsafe_sub src off len = CamlinternalBulkOps.unsafe_array_sub src off len',
        ("append_prim", "caml_array_append"): 'CamlinternalBulkOps.array_append',
        ("concat", "caml_array_concat"): 'CamlinternalBulkOps.array_concat',
        ("unsafe_blit", "caml_array_blit"):
            'let unsafe_blit src soff dst doff len = CamlinternalBulkOps.array_blit src soff dst doff len',
        ("unsafe_fill", "caml_array_fill"):
            'let[@inline] unsafe_fill dst off len value = CamlinternalBulkOps.unsafe_array_fill dst off len value',
        ("create_float", "caml_array_create_float"): 'CamlinternalBulkOps.array_create_float',
        ("create", "caml_floatarray_create"): 'CamlinternalBulkOps.floatarray_create',
    },
    "int.ml": _FORMAT_INT,
    "uchar.ml": _FORMAT_INT,
    **{kind + ".ml": {
        ("format", f"caml_{kind}_format"): f"CamlinternalIntFmt.format_{kind}",
        ("of_string", f"caml_{kind}_of_string"): f"CamlinternalIntFmt.parse_{kind}",
    } for kind in _NUMERIC_TYPES},
    "camlinternalFormat.ml": {
        **_FORMAT_INT,
        **{(f"format_{kind}", f"caml_{kind}_format"): f"CamlinternalIntFmt.format_{kind}"
           for kind in _NUMERIC_TYPES},
    },
    "scanf.ml": {
        (f"{kind}_of_string", f"caml_{kind}_of_string"): f"CamlinternalIntFmt.parse_{kind}"
        for kind in _NUMERIC_TYPES
    },
    "float.ml": floatarray_overrides(),
    **{direction + "_channel.ml": channel_overrides(direction, io,
        [("is_binary_mode", "caml_ml_is_binary_mode", ""), ("isatty", "caml_sys_isatty", "")] +
        ([("set_buffered", "caml_ml_set_buffered", "b"), ("is_buffered", "caml_ml_is_buffered", "")]
         if direction == "out" else []))
       for direction, io in (("in", "input"), ("out", "output"))},
}

# Keep the ARC-specific parts next to the overlay modules, and splice them
# into the original upstream module so its types and public wrappers stay shared.
_SOURCE_FRAGMENTS: dict[str, tuple[str, str]] = {
    "digest.ml": (
        "(* BLAKE2 hashing, parameterized by hash size *)",
        "\n(* Default exported implementation is MD5 *)",
    ),
    "effect.ml": (
        'let () =\n  let printer = function',
        'type last_fiber [@@immediate]',
    ),
    "lexing.ml": (
        'external c_engine : lex_tables',
        '\nlet engine tbl state buf =',
    ),
    "parsing.ml": (
        'external parse_engine :',
        '\nlet env =',
    ),
    "random.ml": (
        '  external next: t -> (int64[@unboxed])',
        '\n  let mk i1 i2 i3 i4 =',
    ),
    "weak.ml": (
        "external create : int -> 'a t",
        '\nlet fill ar ofs len x =',
    ),
}


_COMPAT_PATCHES: dict[str, list[tuple[str, str]]] = {
    "effect.ml": [
        (
            'stack = "caml_continuation_use_and_update_handler_noexc" [@@noalloc]',
            'stack = "caml_continuation_use_and_update_handler_noexc"',
        ),
    ],
    "weak.ml": [
        ("(Sys.max_array_length - additional_values)", "Sys.max_array_length"),
    ],
    "stdlib.ml": [
        (
            'type in_channel\ntype out_channel',
            'type in_channel = CamlinternalChannel.in_channel\n'
            'type out_channel = CamlinternalChannel.out_channel',
        ),
    ],
    "bytes.ml": [
        (
            '  else unsafe_fill s ofs len c',
            '  else CamlinternalBulkOps.unsafe_fill_bytes s ofs len c',
        ),
        (
            '    unsafe_blit s ofs r 0 len;\n'
            '    r',
            '    CamlinternalBulkOps.unsafe_blit_bytes s ofs r 0 len;\n'
            '    r',
        ),
    ],
    "iarray.ml": [
        (
            'external concat : \'a iarray list -> \'a iarray = "caml_array_concat"\n'
            '\n'
            'external append_prim : \'a iarray -> \'a iarray -> \'a iarray = "caml_array_append"\n'
            'external unsafe_sub : \'a iarray -> int -> int -> \'a iarray = "caml_array_sub"',
            'external opaque_cast : \'a -> \'b = "%opaque"\n'
            "let concat (lst : 'a iarray list) : 'a iarray =\n"
            '  opaque_cast (CamlinternalBulkOps.array_concat (opaque_cast lst))\n'
            "let append_prim (a : 'a iarray) (b : 'a iarray) : 'a iarray =\n"
            '  opaque_cast (CamlinternalBulkOps.array_append (opaque_cast a) (opaque_cast b))\n'
            "let unsafe_sub (a : 'a iarray) (o : int) (l : int) : 'a iarray =\n"
            '  opaque_cast (CamlinternalBulkOps.array_sub (opaque_cast a) o l)',
        ),
    ],
    "uchar.mli": [
        (
            'val to_int : t -> int',
            'external to_int : t -> int = "%identity"',
        ),
        (
            'val unsafe_of_int : int -> t',
            'external unsafe_of_int : int -> t = "%identity"',
        ),
    ],

}


_EXTERNAL_DECLARATION = re.compile(
    r'^(?P<indent>[ \t]*)external[ \t]+(?P<name>\w+)'
    r'(?P<annotation>\s*:[^=]+?)\s*=\s*"(?P<primitive>[^"\n]+)"'
    r'(?:\s+"[^"\n]+")*(?:[ \t]+\[@@\w+\])*(?=[ \t]*$)',
    re.MULTILINE,
)


def apply_compat_patches(filename: str, text: str) -> str:
    for old, new in _COMPAT_PATCHES.get(filename, []):
        if old not in text:
            raise RuntimeError(f"compat patch mismatch in {filename}: {old!r}")
        text = text.replace(old, new)

    overrides = _EXTERNAL_OVERRIDES.get(filename)
    if overrides is None:
        return text
    remaining = set(overrides)

    def replace(match: re.Match[str]) -> str:
        indent, name, annotation, primitive = match.group(
            "indent", "name", "annotation", "primitive"
        )
        key = (name, primitive)
        if key not in overrides:
            return match[0]
        if key not in remaining:
            raise RuntimeError(f"ambiguous external override in {filename}: {key!r}")
        remaining.remove(key)
        replacement = overrides[key]
        if replacement is Signature.KEEP:
            return f"{indent}val {name}{annotation}"
        if replacement is Signature.COMPACT:
            return f"{indent}val {name} " + " ".join(annotation.split())
        if replacement.startswith(("external ", "let ", "let[", "val ")):
            return indent + replacement
        return f"{indent}let {name} = {replacement}"

    text = _EXTERNAL_DECLARATION.sub(replace, text)
    if remaining:
        raise RuntimeError(f"missing external overrides in {filename}: {sorted(remaining)!r}")
    return text


def materialize_sources(
    vendor_src: Path, overlay_dir: Path, work_src: Path
) -> dict[str, tuple[str, Path | None, Path | None]]:
    """Copy upstream + overlay .mli/.ml into work_src and run expand_module_aliases.awk."""
    if work_src.exists():
        shutil.rmtree(work_src)
    work_src.mkdir(parents=True, exist_ok=True)

    awk_script = vendor_src / "expand_module_aliases.awk"
    modules = parse_stdlib_modules(vendor_src / "StdlibModules")
    for previous, current in zip(_EARLY_MODULES, _EARLY_MODULES[1:]):
        if previous in modules and current not in modules:
            modules.insert(modules.index(previous) + 1, current)
    if (vendor_src / "std_exit.ml").exists() or (overlay_dir / "std_exit.ml").exists():
        if "std_exit" not in modules:
            modules.append("std_exit")

    if (overlay_dir.parent / "stdlib__fiber.ml").exists() and "fiber" not in modules:
        modules.append("fiber")

    extra_file = overlay_dir / "EXTRA_MODULES"
    if extra_file.exists():
        for ln in extra_file.read_text(encoding="utf-8").splitlines():
            mod = ln.split("#", 1)[0].strip()
            if mod and mod not in modules:
                modules.append(mod)

    resolved: dict[str, tuple[str, Path | None, Path | None]] = {}
    awk_bin = shutil.which("awk") or "awk"

    def resolve_one(base: str, ext: str) -> tuple[str, Path | None]:
        filename = f"{base}.{ext}"
        dst = work_src / filename
        if (base, ext) == ("fiber", "ml"):
            src, layer = overlay_dir.parent / "stdlib__fiber.ml", "overlay"
        else:
            overlays = [overlay_dir / filename]
            if base.startswith("camlinternal"):
                overlays.append(overlay_dir.parent / filename)
            candidates = [(path, "overlay") for path in overlays] + [(vendor_src / filename, "upstream")]
            selected = next(((path, layer) for path, layer in candidates if path.exists()), None)
            if selected is None:
                return "missing", None
            src, layer = selected

        fragment = _SOURCE_FRAGMENTS.get(filename) if layer == "upstream" else None
        needs_awk = base == "stdlib" or (base.endswith("Labels") and ext == "mli")
        fiber_alias = ""
        if needs_awk and awk_script.exists():
            proc = subprocess.run(
                [awk_bin, "-f", str(awk_script), filename],
                cwd=str(src.parent),
                text=True,
                capture_output=True,
                check=True,
            )
            if base == "stdlib" and "fiber" in modules:
                fiber_alias = "\nmodule Fiber = Stdlib__Fiber\n"
            original, text = None, proc.stdout
        else:
            original = text = src.read_text(encoding="utf-8")
            if fragment is not None:
                first, last = fragment
                start = text.find(first)
                end = text.find(last, start + len(first))
                if start == -1 or end == -1 or text.count(first) != 1 or text.count(last) != 1:
                    raise RuntimeError(f"overlay fragment boundaries changed in {src}")
                replacement = (overlay_dir / f"{base}_runtime.ml.inc").read_text(encoding="utf-8")
                text = text[:start] + replacement + text[end:]
        text = apply_compat_patches(filename, text) + fiber_alias
        if text == original:
            shutil.copy2(src, dst)
        else:
            dst.write_text(text, encoding="utf-8")
        return ("overlay" if fragment else layer), dst

    for base in modules:
        mli_layer, mli_dst = resolve_one(base, "mli")
        ml_layer, ml_dst = resolve_one(base, "ml")
        layer = next(kind for kind in ("overlay", "upstream", "missing")
                     if kind in (mli_layer, ml_layer))
        resolved[base] = layer, mli_dst, ml_dst

    return resolved


def compflags_for(base: str, ext: str) -> list[str]:
    flags: list[str] = []
    if base in _NO_PERVASIVES:
        flags.append("--nopervasives")
    if base == "stdlib" or base.endswith("Labels") or base == "float":
        flags.append("--no-alias-deps")
    if (base.endswith("Labels") and ext == "ml") or (base == "float" and ext == "ml"):
        flags.append("--nolabels")
    return flags


def dependency_rows(text: str):
    for line in text.replace("\\\n", " ").splitlines():
        target, delimiter, dependencies = line.partition(":")
        if delimiter:
            yield target.strip(), dependencies.split()


def dependency_order(roots, deps, cycle_error=None):
    state = {}
    order = []

    def visit(unit):
        if unit in state:
            if state[unit] == "visiting" and cycle_error is not None:
                raise RuntimeError(cycle_error.format(unit))
            return
        state[unit] = "visiting"
        for dep in deps.get(unit, ()):
            visit(dep)
        state[unit] = "done"
        order.append(unit)

    for unit in roots:
        visit(unit)
    return order


def parse_cmi_deps(depend_path: Path, bases: list[str]) -> list[str]:
    """Topologically order module basenames for .mli -> .cmi compilation."""
    prefix_to_base = {unit_prefix(b): b for b in bases}
    deps: dict[str, list[str]] = {b: [] for b in bases}

    def add_dependency(unit, dependency):
        if unit in deps and dependency in deps and dependency not in deps[unit]:
            deps[unit].append(dependency)

    if depend_path.exists():
        for target, references in dependency_rows(depend_path.read_text(encoding="utf-8")):
            if not target.endswith(".cmi"):
                continue
            unit = prefix_to_base.get(target[:-4])
            if unit is None:
                continue
            for ref in references:
                if ref.endswith(".cmi"):
                    dep = prefix_to_base.get(ref[:-4])
                    if dep != unit:
                        add_dependency(unit, dep)

    for base in bases:
        if base not in _NO_PERVASIVES:
            add_dependency(base, "stdlib")
    for base in _EARLY_MODULES:
        add_dependency("stdlib", base)
    for base in (*_EARLY_MODULES[2:], "fiber"):
        add_dependency(base, _PRIMITIVES)
    add_dependency("camlinternalBulkOps", "camlinternalSlice")
    add_dependency("camlinternalChannel", "camlinternalBulkOps")
    add_dependency("camlinternalMarshal", "camlinternalBulkOps")
    add_dependency("camlinternalMarshal", "camlinternalChannel")

    return dependency_order(bases, deps)


def assemble_unit(run, ssa_path, reuse_objects):
    asm_path = ssa_path.with_suffix(".s")
    obj_path = ssa_path.with_suffix(".o")
    if reuse_objects is not None:
        previous_obj = reuse_objects / obj_path.name
        previous_asm = reuse_objects / asm_path.name
        if (previous_obj.is_file() and previous_asm.is_file()
                and previous_asm.read_bytes() == asm_path.read_bytes()):
            shutil.copyfile(previous_obj, obj_path)
            return "", None
    assembled = run(["cc", "-c", "-fPIC", str(asm_path), "-o", str(obj_path)])
    return ("cc-as", assembled) if assembled.returncode else ("", None)


def include_flags(dirs):
    return [arg for directory in dirs for arg in ("-I", str(directory))]


def compile_interface(run, compiler, path, prefix, includes, flags=()):
    return run([str(compiler), "compile-mli", "--nostdlib", *include_flags(includes),
                "--cmi-prefix", str(prefix), *flags, str(path)])


def compile_to_assembly(run, compiler, qbe, qbe_target, path, ssa, flags):
    result = run([str(compiler), "compile", *flags, str(path), "-o", str(ssa)])
    if result.returncode:
        return "compile-ml", result
    result = run([str(qbe), "-t", qbe_target, "-o", str(ssa.with_suffix(".s")), str(ssa)])
    return ("qbe", result) if result.returncode else ("", None)


def compile_implementation(run, compiler, qbe, qbe_target, path, ssa, flags, reuse_objects,
                           describe_error):
    phase, failure = compile_to_assembly(run, compiler, qbe, qbe_target, path, ssa, flags)
    if failure is None:
        phase, failure = assemble_unit(run, ssa, reuse_objects)
    ml_ok = phase != "compile-ml"
    return CompileResult(mli_ok=True, ml_ok=ml_ok, qbe_ok=ml_ok and phase != "qbe",
                         as_ok=failure is None, stage_failed=phase,
                         error=describe_error(failure) if failure is not None else "")


def process_error(failure):
    return extract_first_error(failure.stderr, failure.stdout)


def compile_stdlib(
    ocamlcc: Path,
    qbe: Path,
    qbe_target: str,
    vendor_src: Path,
    overlay_dir: Path,
    out_dir: Path,
    work_src: Path,
    source_bundle: Path | None = None,
    *,
    run=run_cmd,
    reuse_objects: Path | None = None,
) -> tuple[list[ModuleResult], list[Path]]:
    if out_dir.exists():
        shutil.rmtree(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    resolved = materialize_sources(vendor_src, overlay_dir, work_src)
    mli_order = parse_cmi_deps(vendor_src / ".depend", list(resolved.keys()))
    if source_bundle is not None:
        write_source_bundle(source_bundle, resolved, mli_order)

    mli_errors: dict[str, str] = {}
    for base in mli_order:
        _layer, mli_path, _ml_path = resolved[base]
        if mli_path is None:
            continue
        cmi_prefix = out_dir / unit_prefix(base)
        p_mli = compile_interface(run, ocamlcc, mli_path, cmi_prefix,
                                  [out_dir], compflags_for(base, "mli"))
        if p_mli.returncode != 0:
            mli_errors[base] = extract_first_error(p_mli.stderr, p_mli.stdout)

    archive = out_dir / "libocamlstdlib.a"
    # During the build only successfully assembled units may supply facts.
    # Publish the archive summary after the loose-object phase finishes.
    archive.unlink(missing_ok=True)
    archive.with_suffix(".a.opt").unlink(missing_ok=True)
    for sidecar in out_dir.glob("*.exports"):
        sidecar.unlink()

    def publish_archive(objects: list[Path]) -> None:
        archive.unlink(missing_ok=True)
        for command in (
            ["ar", "rcs", str(archive), *map(str, objects)],
            [str(ocamlcc), "archive-opt", str(archive), *[str(obj.with_suffix(".opt")) for obj in objects]],
        ):
            result = run(command)
            if result.returncode:
                raise RuntimeError(process_error(result))

    results: list[ModuleResult] = []
    built_objs: list[Path] = []

    for base, (layer, mli_path, ml_path) in resolved.items():
        prefix = unit_prefix(base)
        cmi_prefix = out_dir / prefix
        ssa_path = out_dir / f"{prefix}.ssa"
        obj_path = out_dir / f"{prefix}.o"

        if ml_path is None or base in mli_errors:
            status = CompileResult.skipped(mli_errors.get(base))
        else:
            flags = [
                "--target", qbe_target, "--nostdlib", "-I", str(out_dir), "--mod",
                "--emit-opt", "--stdlib-dir", str(out_dir),
                *([] if mli_path is not None else ["--emit-cmi"]),
                "--cmi-prefix", str(cmi_prefix), *compflags_for(base, "ml"),
            ]
            status = compile_implementation(
                run, ocamlcc, qbe, qbe_target, ml_path, ssa_path, flags, reuse_objects, process_error)
            if status.as_ok:
                built_objs.append(obj_path)
                summary = run([str(ocamlcc), "object-opt", str(obj_path.with_suffix(".opt"))])
                if summary.returncode != 0:
                    raise RuntimeError(process_error(summary))

        results.append(ModuleResult(base, prefix, layer, **asdict(status)))

    if built_objs:
        publish_archive(built_objs)

    return results, built_objs


@dataclass
class TestResult:
    name: str
    status: str  # PASS, SKIP_EXPECT, SKIP_MULTIFILE, SKIP_OTHER, FAIL_ML, FAIL_QBE, FAIL_LINK, FAIL_RUN, FAIL_DIFF
    detail: str


def parse_ocamltest_header(src: str) -> str | None:
    m = re.search(r"\(\*\s*TEST\b(.*?)\*\)", src, re.DOTALL)
    return m.group(1) if m else None


def find_reference_file(ml_file: Path) -> Path | None:
    cand1 = ml_file.with_suffix(".reference")
    if cand1.exists():
        return cand1
    cand2 = Path(str(ml_file) + ".reference")
    if cand2.exists():
        return cand2
    return None


def run_lib_tests(
    testsuite_dir: Path,
    ocamlcc: Path,
    qbe: Path,
    qbe_target: str,
    stdlib_out: Path,
    rt_dir: Path,
    test_build_dir: Path,
    patterns: list[str] | None = None,
) -> list[TestResult]:
    if test_build_dir.exists():
        shutil.rmtree(test_build_dir)
    test_build_dir.mkdir(parents=True, exist_ok=True)

    runtime_units = (
        "pal", "pal_ctx", "arc", "slab", "cycle", "weak", "primitives", "closure",
        "fiber", "builtins", "main_entry",
    )
    archive = stdlib_out / "libocamlstdlib.a"
    link_inputs = [str(archive)] if archive.exists() else []
    link_inputs.extend(str(rt_dir / (name + ".o")) for name in runtime_units)

    def run_test(ml_file: Path, rel_name: str) -> TestResult:
        def result(status, message=""):
            return TestResult(rel_name, status, message)

        source = ml_file.read_text(encoding="utf-8", errors="replace")
        header = parse_ocamltest_header(source)
        if header is None:
            return result("SKIP_OTHER", "helper file without (* TEST *)")
        if re.search(r"\bexpect\b", header):
            return result("SKIP_EXPECT", "toplevel expect test")
        if re.search(r"\b(?:all_modules\s*=|modules\s*=|include\s+|script\b|bytecode\b|C\b)", header):
            return result("SKIP_MULTIFILE", "requires external modules/C stubs/ocamltest directive")

        flags = ["--nolabels"] if "-nolabels" in header else []
        arguments = re.search(r'\barguments\s*=\s*"([^"]*)"', header)
        run_args = shlex.split(arguments[1].replace("${test_build_directory}", str(test_build_dir))) if arguments else []
        stem = f"{ml_file.parent.name}__{ml_file.stem}"
        ssa, asm, exe, run_dir = (test_build_dir / (stem + ext) for ext in (".ssa", ".s", "", "-work"))
        shutil.copytree(ml_file.parent, run_dir)

        phase, failure = compile_to_assembly(
            run_cmd, ocamlcc, qbe, qbe_target, ml_file, ssa,
            ["--nostdlib", "--stdlib-dir", str(stdlib_out), *flags],
        )
        if failure is not None:
            return result("FAIL_ML" if phase == "compile-ml" else "FAIL_QBE", process_error(failure))
        linked = run_cmd(["cc", str(asm), *link_inputs, "-lm", "-o", str(exe)])
        if linked.returncode != 0:
            return result("FAIL_LINK", process_error(linked))
        executed = run_cmd([str(exe), *run_args], cwd=run_dir, merge_stderr=True)
        if executed.returncode != 0:
            return result("FAIL_RUN", f"exit {executed.returncode}: {process_error(executed)}")
        reference = find_reference_file(ml_file)
        if reference is not None:
            expected = reference.read_text(encoding="utf-8", errors="surrogateescape")
            if executed.stdout != expected:
                return result("FAIL_DIFF", f"stdout mismatch vs {reference.name}")
        return result("PASS")

    results = []
    for suite in sorted(testsuite_dir.glob("lib-*")):
        if suite.is_dir():
            for file in sorted(suite.glob("*.ml")):
                rel_name = f"{suite.name}/{file.name}"
                if not patterns or any(fnmatch.fnmatchcase(rel_name, pattern) for pattern in patterns):
                    results.append(run_test(file, rel_name))
    return results


def write_report(
    report_path: Path,
    mod_results: list[ModuleResult],
    test_results: list[TestResult] | None,
) -> None:
    lines: list[str] = []
    total_mods = len(mod_results)
    mli_pass = sum(1 for r in mod_results if r.mli_ok)
    full_pass = sum(1 for r in mod_results if r.as_ok)
    overlaid = sum(1 for r in mod_results if r.source_layer == "overlay")

    lines.append("# Upstream OCaml Stdlib Compatibility Report")
    lines.append("")
    lines.append(f"- Modules checked: `{total_mods}` (overlaid: `{overlaid}`)")
    lines.append(f"- `.mli` -> `.cmi` passed: `{mli_pass}/{total_mods}`")
    lines.append(f"- Full `.ml` -> `.ssa` -> `.s` -> `.o` passed: `{full_pass}/{total_mods}`")
    lines.append("")
    lines.append("## Module Matrix")
    lines.append("")
    lines.append("| Module | Unit | Source | `.mli` | `.ml` -> `.o` | First Failure |")
    lines.append("|---|---|---|---|---|---|")
    for r in mod_results:
        mli_s = "PASS" if r.mli_ok else "FAIL"
        obj_s = "PASS" if r.as_ok else f"FAIL ({r.stage_failed})"
        err_s = r.error.replace("|", "\\|") if r.error else ""
        lines.append(
            f"| `{r.base}` | `{r.prefix}` | {r.source_layer} | {mli_s} | {obj_s} | {err_s} |"
        )

    if test_results is not None:
        counts: dict[str, int] = {}
        for tr in test_results:
            counts[tr.status] = counts.get(tr.status, 0) + 1
        runnable = [tr for tr in test_results if not tr.status.startswith("SKIP_")]
        passed = counts.get("PASS", 0)
        lines.append("")
        lines.append("## Upstream `lib-*` Test Suite")
        lines.append("")
        lines.append(
            f"- Standalone `.ml` tests passed: `{passed}/{len(runnable)}` "
            f"(skipped: `SKIP_EXPECT={counts.get('SKIP_EXPECT', 0)}`, "
            f"`SKIP_MULTIFILE={counts.get('SKIP_MULTIFILE', 0)}`, "
            f"`SKIP_OTHER={counts.get('SKIP_OTHER', 0)}`)"
        )
        lines.append("")
        lines.append("| Test | Status | Detail |")
        lines.append("|---|---|---|")
        for tr in test_results:
            det = tr.detail.replace("|", "\\|")
            lines.append(f"| `{tr.name}` | {tr.status} | {det} |")

    report_path.write_text("\n".join(lines) + "\n", encoding="utf-8", errors="backslashreplace")


def write_source_bundle(
    output: Path,
    resolved: dict[str, tuple[str, Path | None, Path | None]],
    mli_order: list[str],
) -> None:
    with output.open("wb") as bundle:
        bundle.write(b"occ-stdlib-sources-v1\n")
        for ext, order, index in (("mli", mli_order, 1), ("ml", resolved, 2)):
            for base in order:
                source = resolved[base][index]
                if source is None:
                    continue
                contents = source.read_bytes()
                flags = ",".join(compflags_for(base, ext)) or "-"
                header = f"{source.name} {unit_prefix(base)} {flags} {len(contents)}\n"
                bundle.write(header.encode("ascii"))
                bundle.write(contents)


def source_dependencies(vendor_src: Path, overlay_dir: Path) -> list[Path]:
    stdlib = overlay_dir.parent
    return [
        stdlib, overlay_dir, vendor_src,
        *sorted(vendor_src.iterdir()), *sorted(overlay_dir.iterdir()),
        *sorted(stdlib.glob("camlinternal*.ml")), *sorted(stdlib.glob("camlinternal*.mli")),
        stdlib / "stdlib__fiber.ml",
    ]


def main() -> int:
    parser = argparse.ArgumentParser(description="Build & test upstream OCaml stdlib with overlay")
    parser.add_argument("--tests", nargs="+", help="Select upstream paths by glob, e.g. 'lib-bigarray/*'")
    parser.add_argument("--reuse-stdlib", action="store_true", help="Reuse the last stdlib build and module receipt")
    parser.add_argument("--skip-tests", action="store_true", help="Only compile stdlib modules")
    parser.add_argument("--depfile", type=Path)
    parser.add_argument("--source-bundle", type=Path)
    parser.add_argument("--report", default="build/stdlib_compat/report.md")
    args = parser.parse_args()

    root = Path(__file__).absolute().parent.parent
    ocamlcc = root / "build/bin/occ"
    qbe = root / "build/qbe/qbe"
    rt_dir = root / "build/rt"
    vendor_src = root / "vendor/ocaml-stdlib/src"
    testsuite_dir = root / "vendor/ocaml-stdlib/testsuite/tests"
    overlay_dir = root / "stdlib/overlay"
    compat_dir = root / "build/stdlib_compat"
    work_src = compat_dir / "src"
    out_dir = root / "build/stdlib"
    test_build_dir = compat_dir / "tests"
    report_path = root / args.report

    if args.source_bundle is not None and args.depfile is None:
        import tempfile

        with tempfile.TemporaryDirectory(prefix="occ-stdlib-") as temp:
            resolved = materialize_sources(vendor_src, overlay_dir, Path(temp) / "src")
            mli_order = parse_cmi_deps(vendor_src / ".depend", list(resolved))
            write_source_bundle(args.source_bundle, resolved, mli_order)
        return 0

    for req in (ocamlcc, qbe, vendor_src / "StdlibModules"):
        if not req.exists():
            print(f"error: missing required path {req} (run ninja first?)", file=sys.stderr)
            return 2

    _default_runner.log_dir = compat_dir / "logs" / time.strftime("%Y%m%d-%H%M%S")
    qbe_target = detect_host_qbe_target()
    module_receipt = compat_dir / "modules.json"
    if args.reuse_stdlib:
        mod_results = [ModuleResult(**result) for result in json.loads(module_receipt.read_text())]
    else:
        mod_results, _ = compile_stdlib(
            ocamlcc, qbe, qbe_target, vendor_src, overlay_dir, out_dir, work_src,
            source_bundle=args.source_bundle,
        )
        module_receipt.write_text(json.dumps([asdict(result) for result in mod_results], indent=2))

    test_results: list[TestResult] | None = None
    if not args.skip_tests and testsuite_dir.exists():
        test_results = run_lib_tests(
            testsuite_dir, ocamlcc, qbe, qbe_target, out_dir, rt_dir, test_build_dir, args.tests
        )

    write_report(report_path, mod_results, test_results)

    total_mods = len(mod_results)
    mli_pass = sum(1 for r in mod_results if r.mli_ok)
    full_pass = sum(1 for r in mod_results if r.as_ok)
    print(f"Stdlib modules: mli {mli_pass}/{total_mods}, full .o {full_pass}/{total_mods}")

    if test_results is not None:
        runnable = [tr for tr in test_results if not tr.status.startswith("SKIP_")]
        passed = sum(1 for tr in test_results if tr.status == "PASS")
        print(f"Upstream lib-* standalone tests: {passed}/{len(runnable)} passed (total scanned: {len(test_results)})")
    print(f"Report written to {report_path}")
    print(f"Command logs: {_default_runner.log_dir}")
    (report_path.with_suffix(".json")).write_text(json.dumps(dict(
        modules=[asdict(result) for result in mod_results],
        tests=[asdict(result) for result in test_results] if test_results is not None else None,
        command_logs=str(_default_runner.log_dir)), indent=2))
    if args.depfile is not None:
        sources = source_dependencies(vendor_src, overlay_dir)
        deps = " ".join(str(source.relative_to(root)) for source in sources if source.exists())
        args.depfile.write_text("build/stdlib/libocamlstdlib.a: " + deps + "\n", encoding="utf-8")
    return int(full_pass != total_mods)


if __name__ == "__main__":
    raise SystemExit(main())
