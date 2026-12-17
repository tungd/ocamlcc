"""Exercise compact shared summaries across CLI tools and per-definition summary caching."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


def run(root, tool, *args, cache, fails=False):
    result = subprocess.run(
        [str(tool), *args],
        cwd=root,
        text=True,
        capture_output=True,
        env=dict(os.environ, OCPKG_CACHE=str(cache), OCPKG_JOBS="1"),
        timeout=180,
    )
    assert (result.returncode != 0) == fails, (args, result.stdout, result.stderr)
    return result


def prove(root, tool, *args, cache, fails=False):
    result = run(root, tool, "prove", "--json", *args, cache=cache, fails=fails)
    return json.loads(result.stdout)


def check(tool, tmp_path):
    cache = tmp_path / "cache"

    # Imported local path package (same OCaml signature throughout; contract/body changes invalidate caller)
    mylib = tmp_path / "mylib"
    mylib.mkdir()
    (mylib / "ocpkg.mod").write_text("module mylib\nkind static\nsource .\n")
    (mylib / "mylib.mli").write_text("val probe : string -> bool\n(*@ r = probe p needs {} *)\n")
    (mylib / "mylib.ml").write_text("let probe p = String.length p > 0\n")

    ws = tmp_path / "ws"
    ws.mkdir()
    run(ws, tool, "init", "sumdemo", cache=cache)
    (ws / "ocpkg.mod").write_text(
        f"module sumdemo\nkind exe\nentry src/main.ml\nsource src\nsnapshot default\npath mylib => {mylib}\n"
    )
    src = ws / "src"
    tests_dir = ws / "tests"
    tests_dir.mkdir(exist_ok=True)
    (src / "config.mli").write_text("val present : unit -> bool\n")
    (src / "config.ml").write_text("let present () = true\n")
    (src / "main.mli").write_text(
        "val run : string -> bool\n(*@ r = run p needs {} *)\n"
    )
    (src / "main.ml").write_text(
        "let run p = Config.present () && Mylib.probe p\nlet () = ignore (run \"ok\")\n"
    )
    (tests_dir / "main_test.ml").write_text("let () = assert (Main.run \"ok\")\n")
    run(ws, tool, "tidy", cache=cache)

    # 1. Cold prove -> cache miss (computed >= 1, reused = 0)
    cold = prove(ws, tool, "Main.run", cache=cache)
    assert cold["summary_stats"]["computed"] >= 1, cold
    assert cold["summary_stats"]["reused"] == 0, cold
    assert cold["obligations"][0]["cached"] is False, cold
    assert cold["obligations"][0]["status"] == "proved", cold
    assert cold["obligations"][0]["summary"]["symbol"] == "Main.run", cold
    assert cold["obligations"][0]["summary"]["status"] == "proved", cold

    # 2. Warm prove -> cache hit (reused >= 1, computed = 0)
    warm = prove(ws, tool, "Main.run", cache=cache)
    assert warm["summary_stats"]["reused"] >= 1, warm
    assert warm["summary_stats"]["computed"] == 0, warm
    assert warm["obligations"][0]["cached"] is True, warm

    # 3. Unrelated edit in the same .ml file -> still cache hit!
    (src / "main.mli").write_text(
        "val helper : int -> int\nval run : string -> bool\n(*@ r = run p needs {} *)\n"
    )
    (src / "main.ml").write_text(
        "let helper x = x + 1\n\n(* comment *)\nlet run p = Config.present () && Mylib.probe p\nlet () = ignore (run \"ok\")\n"
    )
    unrelated = prove(ws, tool, "Main.run", cache=cache)
    assert unrelated["summary_stats"]["reused"] >= 1, unrelated
    assert unrelated["summary_stats"]["computed"] == 0, unrelated
    assert unrelated["obligations"][0]["cached"] is True, unrelated

    # Initialize git baseline BEFORE mutating Config.present and Mylib.probe so diff works later
    subprocess.run(["git", "init", "-q"], cwd=ws, check=True)
    subprocess.run(["git", "config", "user.email", "test@example.com"], cwd=ws, check=True)
    subprocess.run(["git", "config", "user.name", "Test"], cwd=ws, check=True)
    subprocess.run(["git", "add", "."], cwd=ws, check=True)
    subprocess.run(["git", "commit", "-q", "-m", "baseline"], cwd=ws, check=True)

    # 4. Imported path-package contract + body change with IDENTICAL OCaml type -> cache miss!
    (mylib / "mylib.mli").write_text("val probe : string -> bool\n(*@ r = probe p needs {clock} *)\n")
    (mylib / "mylib.ml").write_text("let probe _p = Sys.time () >= 0.\n")
    imp_changed = prove(ws, tool, "Main.run", cache=cache, fails=True)
    assert imp_changed["summary_stats"]["computed"] >= 1, imp_changed
    assert imp_changed["obligations"][0]["cached"] is False, imp_changed
    assert imp_changed["obligations"][0]["status"] == "conflict", imp_changed
    assert imp_changed["obligations"][0]["forbidden"] == ["clock"], imp_changed

    # Restore mylib back to pure so we can isolate callee body edit next (hits prior cache entry!)
    (mylib / "mylib.mli").write_text("val probe : string -> bool\n(*@ r = probe p needs {} *)\n")
    (mylib / "mylib.ml").write_text("let probe p = String.length p > 0\n")
    restored = prove(ws, tool, "Main.run", cache=cache)
    assert restored["obligations"][0]["cached"] is True, restored

    # 5. Callee body edit (Config.present now reads filesystem) -> cache miss & conflict +filesystem!
    (src / "config.ml").write_text('let present () = Sys.file_exists "/etc/hosts"\n')
    callee_changed = prove(ws, tool, "Main.run", cache=cache, fails=True)
    assert callee_changed["summary_stats"]["computed"] >= 1, callee_changed
    assert callee_changed["obligations"][0]["cached"] is False, callee_changed
    assert callee_changed["obligations"][0]["status"] == "conflict", callee_changed
    assert callee_changed["obligations"][0]["forbidden"] == ["filesystem"], callee_changed

    # 6. Check --compact across context, impact, diff, and prove (plus shared JSON summary fields)
    ctx_compact = run(ws, tool, "context", "--compact", "Main.run", cache=cache).stdout.strip()
    assert "Main.run" in ctx_compact and "callers" in ctx_compact and "tests" in ctx_compact, ctx_compact

    imp_compact = run(ws, tool, "impact", "--compact", "Config.present", cache=cache).stdout.strip()
    assert "Config.present" in imp_compact and "impact" in imp_compact and "Main" in imp_compact and "callers" in imp_compact and "tests" in imp_compact, imp_compact

    (src / "main.mli").write_text(
        "val helper : int -> int\nval run : string -> bool\n(*@ r = run p needs {filesystem} *)\n"
    )
    diff_compact = run(ws, tool, "diff", "--compact", "HEAD", cache=cache).stdout.strip()
    assert "Main.run" in diff_compact and "changed" in diff_compact, diff_compact

    prove_compact = run(ws, tool, "prove", "--compact", "Main.run", cache=cache).stdout.strip()
    assert "Main.run" in prove_compact and "proved" in prove_compact, prove_compact

    # Shared JSON summary objects across tools
    for cmd, target in [("context", "Main.run"), ("impact", "Config.present")]:
        data = json.loads(run(ws, tool, cmd, "--json", target, cache=cache).stdout)
        assert "summary" in data and set(data["summary"]) >= {
            "symbol", "fact", "status", "location", "path", "caller_count", "test_count"
        }, (cmd, data)

    # Check disk & clean --global handles shared verification summaries
    disk_data = json.loads(run(ws, tool, "disk", "--json", cache=cache).stdout)
    sum_cats = [c for c in disk_data["categories"] if c["id"] == "shared_summaries"]
    assert len(sum_cats) == 1 and sum_cats[0]["files"] >= 4, disk_data
    run(ws, tool, "clean", "--global", cache=cache)
    disk_after = json.loads(run(ws, tool, "disk", "--json", cache=cache).stdout)
    sum_after = [c for c in disk_after["categories"] if c["id"] == "shared_summaries"]
    assert len(sum_after) == 1 and sum_after[0]["files"] == 0, disk_after


with tempfile.TemporaryDirectory(prefix="ocpkg-summary-cache-test-") as tmp:
    check(Path(sys.argv[1]).resolve(), Path(tmp))
