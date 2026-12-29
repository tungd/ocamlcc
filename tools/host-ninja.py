#!/usr/bin/env python3
"""Generate the compiler, native runtime, and example build edges."""

import argparse
from graphlib import TopologicalSorter
from pathlib import Path
import subprocess


PACKAGE_MODULES = {
    "Ocpkg_types", "Ocpkg_format", "Pkg_bounds", "Pkg_archive", "Pkg_vendor", "Pkg_project",
    "Diagnostics", "Semantic_summary", "Semantic_index", "Semantic_review", "Project_query", "Verification",
    "Http_fetch", "Pkg_progress",
    "Pkg_parallel", "Pkg_build_types", "Pkg_toolchain", "Pkg_compile", "Library_contracts", "Pkg_c_port", "Pkg_disk", "Pkg_prune", "Pkg_merlin", "Workspace",
}

TEST_ARGS = {
    "driver_test": ["$builddir/qbe/qbe", "$builddir/stdlib.sources"],
    "occ_ppx_test": ["$builddir/bin/occ", "$builddir/qbe/qbe", "$builddir/stdlib/libocamlstdlib.a", "$builddir/rt/libocamlrt.a"],
    "occ_cache_mode_test": ["$builddir/bin/occ", "$builddir/qbe/qbe"],
    "mutrec_closure_tail_test": ["$builddir/qbe/qbe"],
    "phi_split_test": ["$builddir/qbe/qbe"],
    "externals_test": ["$builddir/runtime.i", *map(str, sorted(Path("vendor/ocaml-stdlib/src").glob("*.ml"))),
                       "packages/ports/arc-unix/unix.ml", "packages/ports/nghttp2/nghttp2.ml"],
    "ocpkg_format_test": ["packages/snapshots/default.snap"],
    "library_contracts_test": ["$builddir/bin/occ", "$builddir/qbe/qbe", "$builddir/stdlib/libocamlstdlib.a.opt"],
}

# Release builds discover the archives next to occ. Debug builds use sources.
TEST_DEPS = {
    "occ_cache_mode_test": ["$builddir/stdlib.sources", "$builddir/stdlib/libocamlstdlib.a", "$builddir/rt/libocamlrt.a"],
}

EXAMPLES = (
    "hello", "fib", "tail", "bools", "strings", "match", "mutual", "adt",
    "closures", "objects", "loops", "arrays_bytes", "arc_test", "exn",
    "weak_cycle", "cycle_collect", "mod_main", "stdlib_test", "fiber_test", "fiber_io",
    "tupled_letrec", "primitives_test",
)
STDLIB_EXAMPLES = {"objects", "stdlib_test", "fiber_test", "fiber_io", "tupled_letrec", "primitives_test"}
ASAN_EXAMPLES = {
    "adt", "closures", "arrays_bytes", "arc_test", "exn", "weak_cycle",
    "cycle_collect", "mod_main", "stdlib_test", "fiber_test", "fiber_io", "tupled_letrec", "primitives_test",
}


def module_name(path):
    return path.stem[0].upper() + path.stem[1:]


def scan_dependencies(ocamldep, sources):
    output = subprocess.check_output(
        [ocamldep, "-modules", "-one-line", *map(str, sources)], text=True
    )
    return {
        Path(path): modules.split()
        for line in output.splitlines()
        for path, modules in [line.split(":", 1)]
    }


def write_if_changed(path, contents):
    path.parent.mkdir(parents=True, exist_ok=True)
    if path.exists() and path.read_text() == contents:
        return
    temporary = path.with_suffix(path.suffix + ".tmp")
    temporary.write_text(contents)
    temporary.replace(path)


def bootstrap_sources(library, dependencies):
    sources = {
        path for path in library if module_name(path) not in PACKAGE_MODULES
    }
    implementations = {module_name(path): path for path in sources if path.suffix == ".ml"}
    interfaces = {module_name(path): path for path in sources if path.suffix == ".mli"}
    cmi_sources = {**implementations, **interfaces}
    graph = {}
    for path in sorted(sources):
        names = dependencies[path]
        deps = {cmi_sources[name] for name in names if name in cmi_sources}
        if path.suffix == ".ml":
            deps.update(implementations[name] for name in names if name in implementations)
            if module_name(path) in interfaces:
                deps.add(interfaces[module_name(path)])
        graph[path] = sorted(deps)
    return [*TopologicalSorter(graph).static_order(), Path("bin/main.ml")]


def qbe_edges(edge):
    output = "$builddir/qbe/"
    common = ("util", "parse", "abi", "cfg", "mem", "ssa", "alias", "load", "copy", "fold",
              "gvn", "gcm", "simpl", "ifopt", "live", "spill", "rega", "emit")
    targets = {"amd64": ("targ", "sysv", "isel", "emit", "winabi"),
               "arm64": ("targ", "abi", "isel", "emit"),
               "rv64": ("targ", "abi", "isel", "emit")}
    headers = ["$qbe_dir/all.h", "$qbe_dir/ops.h"]
    config = output + "config.h"
    edge(config, "gen_config", [])
    edge(output + "main.o", "cc_qbe", ["$qbe_dir/main.c"], implicit=[*headers, config])
    edge(output + "qbe_lib.o", "cc_qbe", ["$qbe_dir/qbe_lib.c"],
         implicit=[*headers, "$qbe_dir/qbe_lib.h", config])
    for name in common:
        edge(output + name + ".o", "cc_qbe", [f"$qbe_dir/{name}.c"], implicit=headers)
    names = list(common)
    for target, units in targets.items():
        for unit in units:
            name = f"{target}/{unit}"
            names.append(name)
            edge(output + name + ".o", "cc_qbe", [f"$qbe_dir/{name}.c"],
                 implicit=[*headers, f"$qbe_dir/{target}/all.h"])
    objects = [output + name + ".o" for name in names]
    edge(output + "qbe", "link_qbe", [output + "main.o", *objects])
    edge(output + "libqbe.a", "ar", [output + "qbe_lib.o", *objects])


def runtime_edges(edge):
    arc = ("arc", "slab", "cycle", "weak", "primitives")
    common = ("pal", "pal_ctx", *arc, "closure", "fiber", "builtins", "main_entry")
    arc_headers = ("arc_internal.h", "arc.h", "pal.h", "fiber.h",
                   "ocamlcc_bigarray.h", "ocamlcc_bigarray_types.h")
    primitives = ("signals.inc", "bigarray.inc", "math_primitives.inc", "caml_compat.inc",
                  "caml/mlvalues.h", "caml/alloc.h", "caml/custom.h", "caml/callback.h",
                  "caml/fail.h", "caml/hash.h", "caml/intext.h")
    headers = {
        **dict.fromkeys(arc, arc_headers),
        "primitives": (*arc_headers, *primitives), "pal": ("pal.h",),
        "closure": ("arc.h", "fiber.h", "pal.h"), "fiber": arc_headers,
    }
    for variant, rule in (("rt", "cc_rt"), ("asan/rt", "cc_rt_asan"), ("tsan/rt", "cc_rt_tsan")):
        prefix = f"$builddir/{variant}/"
        for unit in common:
            source = f"runtime/{unit}"
            build_rule, extension = ("as_obj", ".S") if unit == "pal_ctx" else (rule, ".c")
            edge(prefix + unit + ".o", build_rule, [source + extension],
                 implicit=[f"runtime/{header}" for header in headers.get(unit, ())])
        edge(prefix + "libocamlrt.a", "ar", [prefix + name + ".o" for name in common])
    # The compiler's own stubs need zstd headers, so they are read unexpanded.
    stubs = "bootstrap/stubs/compiler_stubs.c"
    edge("$builddir/runtime.i", "preprocess_rt", [f"runtime/{unit}.c" for unit in common if unit != "pal_ctx"],
         implicit=[*(f"runtime/{header}" for header in sorted({*arc_headers, *primitives})), stubs],
         raw=stubs)


def example_edges(edge):
    def golden(name, binary, *, variant="", fixture=None, environment="", track_fixture=False):
        directory = f"$builddir/{variant}/" if variant else "$builddir/"
        program = directory + binary
        expected = f"tests/{fixture or name}.expected"
        inputs = [program, expected] if track_fixture else [program]
        captured = directory + name + ".out"
        edge((variant or "test") + "_" + name, "compare_output", [], implicit=inputs,
             program=environment + program, capture=captured, expected=expected,
             redirect=captured + (" 2>&1" if variant == "tsan" else ""),
             mode=f"({variant.upper()})" if variant else "", name=name)

    for name in EXAMPLES:
        base = "$builddir/" + name
        stdlib_inputs = ["$stdlibdir/libocamlstdlib.a"] if name in STDLIB_EXAMPLES else []
        if name == "mod_main":
            extra = ["$builddir/mod_lib.s"]
        else:
            implicit = ["$builddir/bin/occ"]
            flags = ""
            if stdlib_inputs:
                implicit.append("$stdlibdir/stdlib.cmi")
                flags = "--nostdlib -I $stdlibdir"
            edge(base + ".ssa", "occ_ssa", [f"examples/{name}.ml"], implicit=implicit, flags=flags)
            edge(base + ".s", "qbe_ssa", [base + ".ssa"], implicit=["$builddir/qbe/qbe"])
            extra = stdlib_inputs
        edge(base, "cc_link", [base + ".s", *extra, "$builddir/rt/libocamlrt.a"])
        golden(name, name)
        if name in ASAN_EXAMPLES:
            asan_base = "$builddir/asan/" + name
            edge(asan_base, "cc_link_asan", [base + ".s", *extra, "$builddir/asan/rt/libocamlrt.a"])
            golden(name, name, variant="asan")

    golden("pic_so", "pic_so_host", environment="env LD_LIBRARY_PATH=$builddir DYLD_LIBRARY_PATH=$builddir ",
           track_fixture=True)
    for variant in ("", "asan", "tsan"):
        golden("mt_ffi", "mt_ffi_host", variant=variant, track_fixture=True)
    for variant in ("", "asan"):
        bindgen_host = "bindgen_host_bin" if variant else "bindgen_host"
        golden("bindgen", bindgen_host, variant=variant, fixture="bindgen_host", track_fixture=True)
        golden("stdlib_runtime", "stdlib_runtime", variant=variant, track_fixture=True)
    golden("cc_reserved_race", "cc_reserved_race", variant="tsan", track_fixture=True)


def build_graph(library, binaries, tests, dependencies):
    lines = ["# Generated by tools/host-ninja.py. Edit the source or generator.", ""]

    def edge(output, rule, inputs, *, implicit=(), outputs=(), **variables):
        if outputs:
            output += " | " + " ".join(outputs)
        inputs = " ".join(map(str, inputs))
        if implicit:
            inputs = " | ".join((inputs, " ".join(implicit))).lstrip()
        lines.append(f"build {output}: {rule} {inputs}".rstrip())
        lines.extend(f"  {key} = {value}" for key, value in variables.items() if value)

    # A deleted source must trigger graph regeneration before Ninja checks its consumers.
    for sources in (library, binaries, tests):
        files = [str(path) for path in sources if path.parts[0] != "$host"]
        if files:
            edge(" $\n    ".join(files), "phony", [])
    lines.append("")

    implementations = {
        module_name(path): path for path in library if path.suffix == ".ml"
    }
    interfaces = {
        module_name(path): path for path in library if path.suffix == ".mli"
    }
    roots = {
        module_name(path): f"$host/lib/{path.stem}" for path in library
    }

    def unit(path, base, visible, interface=None):
        deps = []
        for name in dependencies[path]:
            if name in visible:
                deps.append(visible[name] + ".cmi")
            if path.suffix == ".ml" and name in implementations:
                deps.append(roots[name] + ".cmx")
        if path.suffix == ".mli":
            edge(base + ".cmi", "host_compile", [path], implicit=sorted(set(deps)))
        else:
            outputs = [base + ".o"]
            if interface is None:
                outputs.append(base + ".cmi")
            else:
                deps.append(base + ".cmi")
            edge(base + ".cmx", "host_compile", [path], implicit=sorted(set(deps)), outputs=outputs)

    edge("$host/generated/bigarray_header.ml", "host_header",
         ["runtime/ocamlcc_bigarray_types.h"])
    edge("$host/generated/ocpkg_version.ml", "host_version", ["ocamlcc.opam"])
    for path in library:
        name = module_name(path)
        unit(path, roots[name], roots, interfaces.get(name))

    for archive, modules in [
        ("ocamlcc", implementations.keys() - PACKAGE_MODULES),
        ("ocpkg", implementations.keys() & PACKAGE_MODULES),
    ]:
        graph = {
            name: sorted(set(dependencies[implementations[name]]) & modules)
            for name in sorted(modules)
        }
        order = TopologicalSorter(graph).static_order()
        edge(f"$host/{archive}.cmxa", "host_archive", [roots[name] + ".cmx" for name in order],
             outputs=[f"$host/{archive}.a"])

    for path in binaries:
        visible = {**roots, "Ocpkg_version": "$host/bin/ocpkg_version"}
        unit(path, f"$host/bin/{path.stem}", visible)
    edge("$host/digest_stat.o", "host_c", ["lib/digest_stat.c"])
    edge("$host/sha256_stub.o", "host_c", ["lib/sha256_stub.c"])
    edge("$host/qbe_embed_stub.o", "host_c", ["lib/qbe_embed_stub.c"],
         implicit=["vendor/qbe/qbe_lib.h"], cflags="-Ivendor/qbe")
    edge("$host/compile_profile_stub.o", "host_c", ["lib/compile_profile_stub.c"])
    edge("$host/ocpkg_curl.o", "host_c", ["bin/ocpkg_curl.c"])
    edge("$host/curl-link.args", "host_curl_link_args", ["tools/curl-link-flags.sh"])
    edge("bootstrap_ocpkg_sources", "phony", [p for p in library if p.parts[0] != "$host"])

    compiler = ["$host/ocamlcc.cmxa", "$host/digest_stat.o", "$host/sha256_stub.o",
                "$host/qbe_embed_stub.o", "$host/compile_profile_stub.o",
                "$builddir/qbe/libqbe.a"]
    package = ["$host/ocpkg.cmxa"]
    edge("$builddir/bin/occ", "host_link", compiler + ["$host/bin/main.cmx"],
         implicit=["$host/ocamlcc.a"])
    edge("$builddir/bin/ocpkg", "host_link",
         compiler + package + ["$host/bin/ocpkg_version.cmx", "$host/bin/ocpkg_main.cmx", "$host/ocpkg_curl.o"],
         implicit=["$host/ocamlcc.a", "$host/ocpkg.a", "$host/curl-link.args"],
         link_args="-args $host/curl-link.args")

    runner = "$host/test/runner.exe"
    unit_cmxs = []
    unit_cmis = []
    test_stems = []
    test_targets = []
    for path in tests:
        stem = path.stem
        test_stems.append(stem)
        unit_base = f"$host/test/{stem}_unit"
        wrapped = unit_base + ".ml"
        edge(wrapped, "host_test_wrap", [path], implicit=["tools/gen-host-test-wrapper.py"])
        deps = []
        for name in dependencies[path]:
            if name in roots:
                deps.append(roots[name] + ".cmi")
            if name in implementations:
                deps.append(roots[name] + ".cmx")
        edge(unit_base + ".cmx", "host_test_compile", [wrapped],
             implicit=sorted(set(deps)),
             outputs=[unit_base + ".o", unit_base + ".cmi"])
        unit_cmxs.append(unit_base + ".cmx")
        unit_cmis.append(unit_base + ".cmi")

    runner_src = "$host/test/runner.ml"
    runner_base = "$host/test/runner"
    edge(runner_src, "host_test_runner_gen", [],
         implicit=["tools/gen-host-test-wrapper.py"],
         tests=" ".join(test_stems))
    edge(runner_base + ".cmx", "host_test_compile", [runner_src],
         implicit=unit_cmis,
         outputs=[runner_base + ".o", runner_base + ".cmi"])
    edge(runner, "host_link",
         compiler + package + unit_cmxs + [runner_base + ".cmx"],
         implicit=["$host/ocamlcc.a", "$host/ocpkg.a"])

    for path in tests:
        stem = path.stem
        args = TEST_ARGS.get(stem, [])
        deps = [*args, *TEST_DEPS.get(stem, [])]
        expected = path.with_suffix(".expected")
        target = f"test_host_{stem}"
        if expected.is_file():
            edge(target, "host_golden_test", [runner], implicit=[*deps, str(expected)],
                 args=" ".join(args), expected=str(expected), test_name=stem)
        else:
            edge(target, "host_test", [runner], implicit=deps,
                 args=" ".join(args), test_name=stem)
        test_targets.append(target)
    edge("test_host", "phony", test_targets)
    for generate in (qbe_edges, runtime_edges, example_edges):
        lines.append("")
        generate(edge)
    return "\n".join(lines) + "\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--depfile", type=Path, required=True)
    parser.add_argument("--bootstrap-sources", type=Path)
    parser.add_argument("--ocamldep", default="ocamldep")
    args = parser.parse_args()

    library = sorted([*Path("lib").glob("*.ml"), *Path("lib").glob("*.mli")])
    binaries = [Path("bin/main.ml"), Path("bin/ocpkg_main.ml")]
    tests = sorted(Path("test").glob("*_test.ml"))
    sources = library + binaries + tests
    dependencies = scan_dependencies(args.ocamldep, sources)
    header = Path("$host/generated/bigarray_header.ml")
    version = Path("$host/generated/ocpkg_version.ml")
    dependencies[header] = dependencies[version] = []
    graph = build_graph(library + [header], binaries + [version], tests, dependencies)
    write_if_changed(args.output, graph)
    if args.bootstrap_sources is not None:
        order = bootstrap_sources(library + [header], dependencies)
        write_if_changed(args.bootstrap_sources, "".join(f"{path}\n" for path in order))
    # Use the absolute directory path to distinguish it from the phony test target.
    test_dir = str(Path("test").absolute()).replace("$", "$$").replace("#", "\\#").replace(" ", "\\ ")
    inputs = " ".join([test_dir, *map(str, sources)])
    write_if_changed(args.depfile, f"{args.output}: {inputs}\n")


if __name__ == "__main__":
    main()
