"""Contract diagnostics through the ordinary compiler and package commands."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

ocpkg = Path(sys.argv[1]).resolve()
occ = ocpkg.with_name("occ")

with tempfile.TemporaryDirectory(prefix="contract-diagnostics-") as tmp:
    root = Path(tmp)
    src = root / "src"
    env = dict(os.environ, OCPKG_CACHE=str(root / "cache"), OCC_CACHE=str(root / "cache"))

    def run(*args, tool=ocpkg, fail=False, **extra):
        p = subprocess.run([tool, *args], cwd=root, env=dict(env, **extra),
                           text=True, capture_output=True, timeout=180)
        assert (p.returncode != 0) == fail, (args, p.returncode, p.stdout, p.stderr)
        return p

    def check(*args, **kwargs):
        return json.loads(run("check", "--json", *args, **kwargs).stdout)["diagnostics"]

    def tool_paths(**kwargs):
        return dict(line.split("=", 1) for line in run("env", **kwargs).stdout.splitlines())

    run("init", "diagnostics")
    paths = tool_paths()
    # Bootstrap has its own stdlib alongside occ. For the checkout and
    # installed prefix, use the directory resolved by the toolchain.
    stdlib = occ.parent / "stdlib"
    if not (stdlib / "stdlib.cmi").exists():
        stdlib = Path(paths["OCC_STDLIB"])
    standalone = ["--nostdlib", "-I", str(stdlib)]
    solver = shutil.which(os.environ.get("OCC_Z3", "z3"))
    if "OCC_Z3" not in os.environ and not solver and occ.with_name("z3").is_file():
        solver = occ.with_name("z3")
    if solver:
        assert paths.get("OCC_Z3") == str(Path(solver).resolve()), paths
    (root / "test").mkdir(exist_ok=True)
    with (root / "ocpkg.mod").open("a") as manifest:
        manifest.write("\ntest probe test/probe.ml test\n")
    (root / "test/probe.ml").write_text('let () = print_endline "ran probe"\n')
    (src / "config.ml").write_text('let present () = Sys.file_exists "config"\n')
    (src / "parser.mli").write_text("val accepts : int -> bool\n(*@ r = accepts n needs {} *)\n")
    (src / "parser.ml").write_text("let accepts n = Config.present () && n >= 0\n")
    (src / "main.ml").write_text('let () = print_endline "ok"\n')
    warning, = check()
    assert warning["code"] == "verification" and warning["severity"] == "warning", warning
    assert warning["location"]["start"]["line"] == 2, warning
    assert "Parser.accepts" in warning["message"] and "needs" in warning["message"], warning
    assert "Config.present -> Sys.file_exists" in warning["message"], warning

    for _ in range(2):
        built = run("build", "-v")
        assert "Parser.accepts" in built.stderr and "Sys.file_exists" in built.stderr, built
    assert "0 fresh units" in built.stderr, built
    assert run("run").stdout == "ok\n"
    strict = run("build", "--verification", "error", "-o", "rejected", fail=True)
    assert "Parser.accepts" in strict.stderr and not (root / "rejected").exists(), strict
    assert "Parser.accepts" not in run("build", "--verification", "off").stderr
    test = run("test", "probe", "--verification", "error", fail=True)
    assert "Parser.accepts" in test.stderr and "ran probe" not in test.stdout, test
    assert "Parser.accepts" in run("test", "probe").stderr
    error, = check("--verification", "error", fail=True)
    assert error["severity"] == "error" and error["code"] == "verification", error
    assert not check("--verification", "off")
    run("check", "--verification", "typo", fail=True)
    # Repair a transitive callee without changing the public signature.
    (src / "config.ml").write_text("let present () = true\n")
    assert not check()
    assert "verification" not in run("build", "--verification", "error").stderr

    (src / "parser.mli").write_text("val accepts : int -> bool\n(*@ r = accepts n needs {} *)\n")
    (src / "config.ml").write_text('let present () = Sys.file_exists "config"\n')
    files = ["src/config.ml", "src/parser.mli", "src/parser.ml", "src/main.ml"]
    for _ in range(2):
        built = run("build", *files, "-o", "native", "-v", tool=occ)
        assert "Parser.accepts" in built.stderr and "Sys.file_exists" in built.stderr, built.stderr[-650:]
    assert "0 compiled" in built.stderr, built.stderr[-650:]
    strict = run("build", *files, "--verification", "error", "-o", "failed", tool=occ, fail=True)
    assert "Parser.accepts" in strict.stderr and not (root / "failed").exists(), strict
    assert "Parser.accepts" not in run("build", *files, "-o", "native", "--verification", "off", tool=occ).stderr

    # A named proof is only meaningful if the compiled module uses the
    # declared interface layout. The hidden function occupies slot 0 in
    # the inferred layout. Only value belongs in the public module.
    api = root / "api"
    api.mkdir()
    (src / "parser.mli").unlink()
    (api / "parser.mli").write_text("val value : int -> int\n(*@ r = value x needs {} *)\n")
    (src / "parser.ml").write_text("let hidden x = x + 20\nlet value (_ : int) = 2\n")
    (src / "main.ml").write_text('let () = Printf.printf "%d\\n" (Parser.value 1)\n')
    for flags in (["--no-cache"], [], []):
        run("build", *flags, "--verification", "error", "api/parser.mli",
            "src/parser.ml", "src/main.ml", "-o", "separate", tool=occ)
        assert run(tool=root / "separate").stdout == "2\n"
    # Uppercase vs lowercase initial is significant on case-sensitive disks.
    (api / "parser.mli").rename(src / "Parser.mli")
    assert not check("--verification", "error")
    assert run("run", "--verification", "error").stdout == "2\n"
    (src / "parser.ml").write_text('let value _ = "wrong"\n')
    assert any(d["severity"] == "error" for d in check("--verification", "off", fail=True))
    (src / "Parser.mli").unlink()
    (src / "main.ml").write_text('let () = print_endline "ok"\n')

    # No external solver is needed to reject effects or check resource lifetimes.
    (src / "parser.mli").write_text(
        "val leak : string -> unit\n(*@ u = leak p borrows {} *)\n"
        "val value : int -> int\n(*@ r = value n ensures r = n *)\n")
    (src / "parser.ml").write_text("let leak p = let _fd = open_in p in ()\nlet value _n = 0\n")
    missing = {"OCC_Z3": "occ-intentionally-missing-solver"}
    assert "OCC_Z3" not in tool_paths(**missing)
    problems = check(**missing)
    assert any("resource" in d["message"] and "unclosed" in d["message"] for d in problems), problems
    assert any("Parser.value" in d["message"] and "Z3" in d["message"] for d in problems), problems
    run("run", "--verification", "error", fail=True, **missing)
    (src / "parser.mli").write_text("val value : int -> int\n(*@ r = value n ensures r = n *)\n")
    (src / "parser.ml").write_text("let value _n = 0\n")
    assert "Z3" in run("build", **missing).stderr
    run("build", *files, "-o", "bad", "--verification", "error", tool=occ, fail=True, **missing)
    (src / "parser.mli").write_text("val value : int -> int\n(*@ unexpected *)\n")
    malformed, = check()
    assert "Invalid contract" in malformed["message"] and malformed["location"]["start"]["line"] == 2
    rejected = run("compile-mli", *standalone, "--verification", "error", "src/parser.mli", tool=occ, fail=True)
    assert "Invalid contract" in rejected.stderr and not (src / "parser.cmi").exists(), rejected
    # The first ill-formed comment must not hide other contracts in the same unit.
    (src / "parser.mli").write_text(
        "val value : int -> int\n(*@ unexpected *)\n"
        "val leak : string -> unit\n(*@ u = leak p borrows {} *)\n")
    (src / "parser.ml").write_text("let value n = n\nlet leak p = let _fd = open_in p in ()\n")
    malformed, leak = check(**missing)
    assert "Invalid contract" in malformed["message"] and "unclosed" in leak["message"]
    (src / "parser.ml").write_text("let value _n = 0\n")
    # Ordinary strings and nested comments containing the marker do not enable checking.
    (src / "parser.mli").write_text('val value : int -> int\n(* nested (*@ harmless *) *)\n')
    assert not check("--verification", "error", **missing)
    (src / "parser.mli").write_text("val value : int -> int\n(*@ r = value n ensures r = n *)\n")
    run("compile-mli", *standalone, "src/parser.mli", tool=occ)
    for command in ("compile", "compile-embedded"):
        result = run(command, *standalone, "-I", "src", "src/parser.ml", "-o", "out", tool=occ, **missing)
        assert "Parser.value" in result.stderr and "Z3" in result.stderr, result.stderr

    # Real arithmetic checks are optional for the ordinary suite.
    if solver:
        broken, = check()
        assert "counterexample" in broken["message"] and "n=" in broken["message"], broken
        assert broken["location"]["start"]["line"] == 2, broken
        assert "counterexample" in run("build", "--contracts").stderr
        strict = run("build", "--verification", "error", fail=True)
        assert "counterexample" in strict.stderr, strict
        # Comment-only repair, unchanged implementation and CMI.
        (src / "parser.mli").write_text("val value : int -> int\n(*@ r = value n ensures r = 0 *)\n")
        assert not check("--verification", "error")
        assert "verification" not in run("build", "--verification", "error", "-v").stderr
        # 31-bit arithmetic wraps while the same native expression fits.
        (src / "parser.mli").write_text(
            "val value : int -> int\n(*@ r = value n requires n = 1073741823 ensures r > n *)\n")
        (src / "parser.ml").write_text("let value n = n + 1\n")
        assert not check("--verification", "error")
        warm = json.loads(run("prove", "Parser.value", "--json").stdout)["obligations"]
        assert any(o["kind"] == "requires" for o in warm) and all(o["cached"] for o in warm), warm
        run("compile-mli", *standalone, "src/parser.mli", tool=occ)
        flags = [*standalone, "--verification", "error", "-I", "src", "src/parser.ml"]
        run("compile", *flags, "-o", "proof.ssa", tool=occ)
        bad = run("compile-embedded", *flags, "-o", "proof.c", tool=occ, fail=True)
        assert "31-bit" in bad.stderr and "n=1073741823" in bad.stderr, bad.stderr
        assert not (root / "proof.c").exists()
