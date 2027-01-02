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
    # Proof failures still carry their JSON report on stdout.
    return result.stderr if fails and "--json" not in args else result.stdout


def prove(root, tool, *args, cache, fails=False):
    out = run(root, tool, "prove", "--json", *args, cache=cache, fails=fails)
    return json.loads(out)["obligations"]


def check(tool, tmp_path):
    cache = tmp_path / "shared_cache"
    repo_root = Path.cwd().resolve()

    # Proving an importing caller alone would miss a broken implementation
    # that still advertises the same roles. Check the port as a root too.
    port = tmp_path / "unix_port"
    (port / "src").mkdir(parents=True)
    (port / "ocpkg.mod").write_text("module unix-port\nkind static\nsource src\n")
    for source in ("unix.ml", "unix.mli"):
        shutil.copyfile(repo_root / "packages/ports/arc-unix" / source, port / "src" / source)
    run(port, tool, "tidy", cache=cache)
    run(port, tool, "check", "--verification", "error", cache=cache)
    checked = prove(port, tool, cache=cache)
    assert all(o["status"] == "proved" for o in checked), checked
    assert {o["symbol"] for o in checked if o["kind"] == "resource"} == {
        "Unix.openfile", "Unix.close", "Unix.read", "Unix.write", "Unix.single_write",
        "Unix.single_write_substring", "Unix.set_nonblock", "Unix.clear_nonblock",
        "Unix.set_close_on_exec", "Unix.clear_close_on_exec", "Unix.fstat", "Unix.fchmod",
        "Unix.lseek", "Unix.ftruncate", "Unix.fsync", "Unix.lockf", "Unix.socket",
        "Unix.bind", "Unix.connect", "Unix.listen", "Unix.getsockname", "Unix.getpeername", "Unix.shutdown",
        "Unix.setsockopt", "Unix.setsockopt_int", "Unix.setsockopt_float",
        "Unix.isatty", "Unix.tcgetattr", "Unix.tcsetattr", "Unix.tcflush",
    }, checked
    assert any(o["symbol"] == "Unix.gettimeofday" and o["kind"] == "needs"
               for o in checked), checked
    needs_syms = {o["symbol"] for o in checked if o["kind"] == "needs"}
    assert {"Unix.gettimeofday", "Unix.time", "Unix.localtime", "Unix.mktime",
            "Unix.gethostname", "Unix.socketpair", "Unix.accept",
            "Unix.stat", "Unix.lstat", "Unix.utimes", "Unix.chmod", "Unix.mkdir",
            "Unix.rmdir", "Unix.unlink", "Unix.rename", "Unix.access", "Unix.realpath",
            "Unix.symlink", "Unix.readlink", "Unix.link", "Unix.truncate",
            "Unix.chdir", "Unix.getcwd", "Unix.opendir", "Unix.readdir",
            "Unix.rewinddir", "Unix.closedir"} <= needs_syms, needs_syms
    print("arc-unix: descriptor, filesystem, network and clock contracts proved")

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

val send : Unix.file_descr -> string -> int
(*@ n = send fd s borrows {fd} *)

val send_closed : Unix.file_descr -> string -> int
(*@ n = send_closed fd s closes {fd} *)

val serve : unit -> unit
(*@ u = serve arg borrows {} *)

val connect : Unix.file_descr -> string -> bool
(*@ r = connect fd path borrows {fd} *)

val set_closed : Unix.file_descr -> unit
(*@ u = set_closed fd closes {fd} *)
"""
    )
    (ws_arc / "src" / "main.ml").write_text(
        """let read_clock () = Unix.gettimeofday ()
let no_services () = Unix.gettimeofday ()
let send fd s = Unix.single_write_substring fd s 0 (String.length s)
let send_closed fd s =
  Unix.close fd;
  Unix.single_write_substring fd s 0 (String.length s)
let serve () =
  let fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () ->
    Unix.set_nonblock fd;
    Unix.setsockopt fd Unix.SO_REUSEADDR true;
    Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    Unix.listen fd 16)
let connect fd path =
  try Unix.connect fd (Unix.ADDR_UNIX path); false
  with Unix.Unix_error (Unix.EINPROGRESS, _, _) -> true
let set_closed fd =
  Unix.close fd;
  Unix.set_nonblock fd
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
    messages = json.loads(run(ws_arc, tool, "check", "--json", cache=cache))["diagnostics"]
    assert any("conditional" in d["message"] and "arc_unix_gettimeofday" in d["message"]
               and d["severity"] == "warning" for d in messages), messages

    bad_obs = prove(ws_arc, tool, "Main.no_services", cache=cache, fails=True)
    assert bad_obs[0]["status"] == "conflict", bad_obs
    assert bad_obs[0]["forbidden"] == ["clock"], bad_obs
    assert "Unix.gettimeofday" in bad_obs[0]["via"][0], bad_obs

    # single_write_substring has no built-in resource role. Its borrow comes
    # from the selected arc-unix interface, including on the exceptional path.
    borrowed = prove(ws_arc, tool, "Main.send", cache=cache)
    assert [(o["kind"], o["status"]) for o in borrowed] == [("resource", "proved")], borrowed
    closed = prove(ws_arc, tool, "Main.send_closed", cache=cache, fails=True)
    assert closed[0]["status"] == "conflict" and "use after close" in closed[0]["reason"], closed

    serve, = prove(ws_arc, tool, "Main.serve", cache=cache)
    assert serve["status"] == "proved", serve
    connect, = prove(ws_arc, tool, "Main.connect", cache=cache)
    assert connect["status"] == "proved", connect
    late, = prove(ws_arc, tool, "Main.set_closed", cache=cache, fails=True)
    assert late["status"] == "conflict" and "use after close" in late["reason"], late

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
    run(ws_cross, tool, "build", "--verification", "error", cache=cache)

    # Mutate ONLY mylib's .ml body (type signature stays identical!): caller immediately loses proof!
    (mylib / "mylib.ml").write_text("let check p = Sys.file_exists p\n")
    broken = prove(ws_cross, tool, "Main.run_check", cache=cache, fails=True)
    assert broken[0]["status"] == "conflict" and broken[0]["forbidden"] == ["filesystem"], broken
    rejected = run(ws_cross, tool, "build", "--verification", "error", cache=cache, fails=True)
    assert "Main.run_check" in rejected and "filesystem" in rejected, rejected

    # Restore pure body, then edit ONLY contract comment in mylib.mli -> warm cache updates!
    (mylib / "mylib.ml").write_text("let check p = String.length p > 0\n")
    assert prove(ws_cross, tool, "Main.run_check", cache=cache)[0]["status"] == "proved"
    (mylib / "mylib.mli").write_text("val check : string -> bool\n")
    # Removing mylib's contract means Mylib.check is now an unmodeled external -> unresolved!
    uncontracted = prove(ws_cross, tool, "Main.run_check", cache=cache, fails=True)
    assert uncontracted[0]["status"] == "unknown", uncontracted
    rejected = run(ws_cross, tool, "build", "--verification", "error", cache=cache, fails=True)
    assert "Main.run_check" in rejected and "unknown" in rejected, rejected


with tempfile.TemporaryDirectory(prefix="ocpkg-lib-contracts-") as tmp:
    check(Path(sys.argv[1]).resolve(), Path(tmp))
