"""Exercise first-party .mli contracts, third-party .mlc packs, and offline pinning."""
import json
import os
from pathlib import Path
import shutil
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
    return result.stderr if fails else result.stdout


def prove(root, tool, *args, cache, fails=False):
    out = run(root, tool, "prove", "--json", *args, cache=cache, fails=fails)
    if fails:
        # prove still writes JSON to stdout before exiting non-zero
        result = subprocess.run(
            [str(tool), "prove", "--json", *args],
            cwd=root,
            text=True,
            capture_output=True,
            env=dict(os.environ, OCPKG_CACHE=str(cache), OCPKG_JOBS="1"),
            timeout=180,
        )
        assert result.returncode != 0
        return json.loads(result.stdout)["obligations"]
    return json.loads(out)["obligations"]


def check(tool, tmp_path):
    cache = tmp_path / "shared_cache"
    repo_root = Path.cwd().resolve()

    # 1a. First-party inline contract in arc-unix (`Unix.gettimeofday` -> `needs {clock}`):
    ws_arc = tmp_path / "ws_arc"
    ws_arc.mkdir()
    run(ws_arc, tool, "init", "arc_caller", cache=cache)
    (ws_arc / "ocpkg.mod").write_text(
        "module arc_caller\nkind exe\nentry src/main.ml\nsource src\nsnapshot default\nrequire arc-unix 0.1.0\n"
    )
    (ws_arc / "src" / "main.mli").write_text(
        """val read_clock : unit -> float
(*@ r = read_clock u needs {clock} *)

val no_services : unit -> float
(*@ r = no_services u needs {} *)
"""
    )
    (ws_arc / "src" / "main.ml").write_text(
        """let read_clock () = Unix.gettimeofday ()
let no_services () = Unix.gettimeofday ()
let () = ignore (read_clock ())
"""
    )
    run(ws_arc, tool, "tidy", cache=cache)
    run(ws_arc, tool, "vendor", "--offline", cache=cache)

    ok_obs = prove(ws_arc, tool, "Main.read_clock", cache=cache)
    assert len(ok_obs) == 1 and ok_obs[0]["kind"] == "needs", ok_obs
    assert ok_obs[0]["status"] == "conditional", ok_obs
    assert any(
        "arc-unix" in a and "arc_unix_gettimeofday" in a
        for a in ok_obs[0]["assumptions"]
    ), ok_obs

    bad_obs = prove(ws_arc, tool, "Main.no_services", cache=cache, fails=True)
    assert bad_obs[0]["status"] == "conflict", bad_obs
    assert bad_obs[0]["forbidden"] == ["clock"], bad_obs
    assert "Unix.gettimeofday" in bad_obs[0]["via"][0], bad_obs

    # 1b. Control: crunch-unix exports the exact same type `Unix.gettimeofday : unit -> float`
    #     with NO contract; it must never inherit arc-unix's inline clause.
    ws_crunch = tmp_path / "ws_crunch"
    ws_crunch.mkdir()
    crunch_lib = tmp_path / "crunch_pkg"
    crunch_lib.mkdir()
    (crunch_lib / "ocpkg.mod").write_text(
        "module crunch-unix\nkind static\nsource .\n"
    )
    shutil.copy2(repo_root / "packages/ports/crunch-unix/unix.mli", crunch_lib / "unix.mli")
    (crunch_lib / "unix.ml").write_text(
        """external time_result : unit -> (float, string) result = "ocpkg_time"
type dir_handle = unit
let opendir _ = ()
let readdir _ = ""
let closedir _ = ()
let chdir = Sys.chdir
let realpath s = s
type stats = { st_size : int }
let stat _ = { st_size = 0 }
type tm = { tm_sec : int; tm_min : int; tm_hour : int; tm_mday : int;
            tm_mon : int; tm_year : int; tm_wday : int; tm_yday : int; tm_isdst : bool }
let gmtime _ = { tm_sec=0; tm_min=0; tm_hour=0; tm_mday=1; tm_mon=0; tm_year=70; tm_wday=4; tm_yday=0; tm_isdst=false }
let gettimeofday () = match time_result () with Ok t -> t | Error m -> raise (Sys_error m)
"""
    )
    run(ws_crunch, tool, "init", "crunch_caller", cache=cache)
    (ws_crunch / "ocpkg.mod").write_text(
        f"module crunch_caller\nkind exe\nentry src/main.ml\nsource src\nsnapshot default\npath crunch-unix => {crunch_lib}\n"
    )
    (ws_crunch / "src" / "main.mli").write_text(
        "val read_clock : unit -> float\n(*@ r = read_clock u needs {clock} *)\n"
    )
    (ws_crunch / "src" / "main.ml").write_text(
        "let read_clock () = Unix.gettimeofday ()\nlet () = ignore (read_clock ())\n"
    )
    run(ws_crunch, tool, "tidy", cache=cache)
    crunch_obs = prove(ws_crunch, tool, "Main.read_clock", cache=cache, fails=True)
    assert crunch_obs[0]["status"] == "unknown", crunch_obs

    # 2. Third-party eqaf 0.10 sidecar pack: pinned in lock, vendored offline into vendor/.contracts,
    #    leaves vendor/eqaf untouched, tampering rejected by verify, replacement strips pack.
    ws_eqaf = tmp_path / "ws_eqaf"
    ws_eqaf.mkdir()
    run(ws_eqaf, tool, "init", "eqaf_caller", cache=cache)
    (ws_eqaf / "ocpkg.mod").write_text(
        "module eqaf_caller\nkind exe\nentry src/main.ml\nsource src\nsnapshot default\nrequire eqaf 0.10\n"
    )
    (ws_eqaf / "src" / "main.mli").write_text(
        "val ct_flag : int -> bool\n(*@ r = ct_flag n needs {} *)\n"
    )
    (ws_eqaf / "src" / "main.ml").write_text(
        "let ct_flag n = Eqaf.bool_of_int n\nlet () = ignore (ct_flag 1)\n"
    )
    tidy_out = run(ws_eqaf, tool, "tidy", cache=cache)
    assert "Contract pack eqaf: pinned r1 (contracts/eqaf/0.10)" in tidy_out, tidy_out
    assert "contracts_pack 1 r1 contracts/eqaf/0.10" in (ws_eqaf / "ocpkg.lock").read_text()

    run(ws_eqaf, tool, "vendor", "--offline", cache=cache)
    assert (ws_eqaf / "vendor" / ".contracts" / "eqaf" / "eqaf.mlc").is_file()
    assert not (ws_eqaf / "vendor" / "eqaf" / "eqaf.mlc").exists()
    run(ws_eqaf, tool, "verify", cache=cache)

    ctx = json.loads(run(ws_eqaf, tool, "context", "--json", "Main.ct_flag", cache=cache))
    assert ctx["symbol"] == "Main.ct_flag", ctx

    # Tampering with vendored contract pack fails verify.
    mlc = ws_eqaf / "vendor" / ".contracts" / "eqaf" / "eqaf.mlc"
    orig_mlc = mlc.read_text()
    mlc.write_text("tampered\n")
    tamper_err = run(ws_eqaf, tool, "verify", cache=cache, fails=True)
    assert "vendored contract pack changed" in tamper_err, tamper_err
    mlc.write_text(orig_mlc)
    run(ws_eqaf, tool, "verify", cache=cache)

    # Replacement strips third-party contract pack (no inherited trust from name match).
    repl_eqaf = tmp_path / "repl_eqaf"
    shutil.copytree(repo_root / "packages/ports/eqaf", repl_eqaf)
    (ws_eqaf / "ocpkg.mod").write_text(
        f"module eqaf_caller\nkind exe\nentry src/main.ml\nsource src\nsnapshot default\nrequire eqaf 0.10\nreplace eqaf => {repl_eqaf}\n"
    )
    tidy_repl = run(ws_eqaf, tool, "tidy", cache=cache)
    assert "Contract pack eqaf: removed r1" in tidy_repl, tidy_repl
    assert "contracts_pack" not in (ws_eqaf / "ocpkg.lock").read_text()

    # 3. Cross-package Path_pkg proof + body mutation invalidation + comment-only .mli invalidation.
    mylib = tmp_path / "mylib"
    mylib.mkdir()
    (mylib / "ocpkg.mod").write_text("module mylib\nkind static\nsource .\n")
    (mylib / "mylib.mli").write_text("val check : string -> bool\n(*@ r = check p needs {} *)\n")
    (mylib / "mylib.ml").write_text("let check p = String.length p > 0\n")

    ws_cross = tmp_path / "ws_cross"
    ws_cross.mkdir()
    run(ws_cross, tool, "init", "cross_app", cache=cache)
    (ws_cross / "ocpkg.mod").write_text(
        f"module cross_app\nkind exe\nentry src/main.ml\nsource src\nsnapshot default\npath mylib => {mylib}\n"
    )
    (ws_cross / "src" / "main.mli").write_text(
        "val run_check : string -> bool\n(*@ r = run_check p needs {} *)\n"
    )
    (ws_cross / "src" / "main.ml").write_text(
        "let run_check p = Mylib.check p\nlet () = ignore (run_check \"ok\")\n"
    )
    run(ws_cross, tool, "tidy", cache=cache)

    clean = prove(ws_cross, tool, "Main.run_check", cache=cache)
    assert clean[0]["status"] == "proved" and clean[0]["assumptions"] == [], clean

    # Mutate ONLY mylib's .ml body (type signature stays identical!): caller immediately loses proof!
    (mylib / "mylib.ml").write_text("let check p = Sys.file_exists p\n")
    broken = prove(ws_cross, tool, "Main.run_check", cache=cache, fails=True)
    assert broken[0]["status"] == "conflict" and broken[0]["forbidden"] == ["filesystem"], broken

    # Restore pure body, then edit ONLY contract comment in mylib.mli -> warm cache updates!
    (mylib / "mylib.ml").write_text("let check p = String.length p > 0\n")
    assert prove(ws_cross, tool, "Main.run_check", cache=cache)[0]["status"] == "proved"
    (mylib / "mylib.mli").write_text("val check : string -> bool\n")
    # Removing mylib's contract means Mylib.check is now an unmodeled external -> unresolved!
    uncontracted = prove(ws_cross, tool, "Main.run_check", cache=cache, fails=True)
    assert uncontracted[0]["status"] == "unknown", uncontracted


with tempfile.TemporaryDirectory(prefix="ocpkg-lib-contracts-") as tmp:
    check(Path(sys.argv[1]).resolve(), Path(tmp))
