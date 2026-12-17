"""Exercise static capability analysis via real ocpkg context and prove CLI."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


def cli(root, tool, *args, fails=False):
    result = subprocess.run(
        [str(tool), *args],
        cwd=root,
        text=True,
        capture_output=True,
        env=dict(os.environ, OCPKG_CACHE=str(root / "cache"), OCPKG_JOBS="1"),
        timeout=180,
    )
    assert (result.returncode != 0) == fails, (args, result.stdout, result.stderr)
    return result.stderr if fails else result.stdout


def prove(root, tool, *args, fails=False):
    result = subprocess.run(
        [str(tool), "prove", "--json", *args],
        cwd=root,
        text=True,
        capture_output=True,
        env=dict(os.environ, OCPKG_CACHE=str(root / "cache"), OCPKG_JOBS="1"),
        timeout=180,
    )
    assert (result.returncode != 0) == fails, (args, result.stdout, result.stderr)
    return json.loads(result.stdout)["obligations"]


def check(tool, root):
    cli(root, tool, "init", "capdemo")
    src = root / "src"

    # 1. Parser.accepts (needs {} + ensures) calling Config.present -> Sys.file_exists:
    #    both `needs` (conflict +filesystem via Config.present -> Sys.file_exists)
    #    and `implementation` (unsupported) are reported independently without Z3.
    (src / "config.mli").write_text(
        "val present : unit -> bool\n(*@ r = present u needs {filesystem} *)\n"
    )
    (src / "config.ml").write_text('let present () = Sys.file_exists "cfg"\n')
    (src / "parser.mli").write_text(
        "val accepts : int -> bool\n(*@ r = accepts n\n    needs {}\n    ensures r = (n >= 0) *)\n"
    )
    (src / "parser.ml").write_text("let accepts n = let _ = Config.present () in n >= 0\n")

    obligations = prove(root, tool, "Parser.accepts", fails=True)
    by_kind = {o["kind"]: o for o in obligations}
    assert set(by_kind) == {"needs", "implementation"}, obligations
    needs = by_kind["needs"]
    assert needs["status"] == "conflict", needs
    assert needs["forbidden"] == ["filesystem"], needs
    assert needs["via"] == ["Config.present -> Sys.file_exists"], needs
    assert needs["inputs"] == {}, needs
    assert by_kind["implementation"]["status"] == "unsupported", by_kind["implementation"]

    # Context also reports static capability summary alongside effects.
    ctx = json.loads(cli(root, tool, "context", "--json", "Parser.accepts"))
    assert ctx["capabilities"]["summary"] == "{filesystem}", ctx["capabilities"]
    assert ctx["capabilities"]["closed"] is True, ctx["capabilities"]
    assert ctx["capabilities"]["capabilities"] == [
        {"capability": "filesystem", "via": ["Config.present", "Sys.file_exists"]}
    ], ctx["capabilities"]

    # Config.present itself declares needs {filesystem} -> proved without Z3!
    cfg_obs = prove(root, tool, "Config.present")
    assert len(cfg_obs) == 1 and cfg_obs[0]["kind"] == "needs" and cfg_obs[0]["status"] == "proved", cfg_obs

    # 2. Removing the Config.present () call repairs Parser.accepts' needs {} (effect-only).
    (src / "parser.mli").write_text(
        "val accepts : int -> bool\n(*@ r = accepts n needs {} *)\n"
    )
    (src / "parser.ml").write_text(
        "let init_flag = Config.present ()\nlet accepts n = n >= 0\n"
    )
    repaired = prove(root, tool, "Parser.accepts")
    assert [(o["kind"], o["status"]) for o in repaired] == [("needs", "proved")], repaired

    # 3. Shadowed local Sys, unused function value, unsaturated partial application,
    #    pure mutual recursion, effectful mutual recursion, clock, opaque callback,
    #    and mixed forbidden capability + opaque callback.
    (src / "cases.mli").write_text(
        """val shadowed : string -> bool
(*@ r = shadowed p needs {} *)

val unused_ref : int -> bool
(*@ r = unused_ref n needs {} *)

val partial : string -> bool
(*@ r = partial x needs {} *)

val pure_even : int -> bool
(*@ r = pure_even n needs {} *)

val fs_ping : int -> bool
(*@ r = fs_ping n needs {} *)

val clock_now : unit -> float
(*@ r = clock_now u needs {clock} *)

val clock_bad : unit -> float
(*@ r = clock_bad u needs {} *)

val apply_cb : (int -> bool) -> int -> bool
(*@ r = apply_cb f n needs {} *)

val mixed_cb : (int -> bool) -> int -> bool
(*@ r = mixed_cb f n needs {} *)

val trav_pure : string list -> bool
(*@ r = trav_pure xs needs {} *)

val trav_fs : string list -> bool
(*@ r = trav_fs xs needs {} *)

val trav_opaque : (string -> bool) -> string list -> bool
(*@ r = trav_opaque cb xs needs {} *)
"""
    )
    (src / "cases.ml").write_text(
        """let shadowed p =
  let module Sys = struct let file_exists _ = false end in
  Sys.file_exists p

let unused_ref n =
  let _ = Sys.file_exists in
  n >= 0

let two_arg a b = let _ = b in Sys.file_exists a
let partial x =
  let _f = two_arg x in
  x = ""

let rec pure_even n = if n = 0 then true else pure_odd (n - 1)
and pure_odd n = if n = 0 then false else pure_even (n - 1)

let rec fs_ping n = if n <= 0 then true else fs_pong (n - 1)
and fs_pong n = if n <= 0 then Config.present () else fs_ping (n - 1)

let clock_now () = Sys.time ()
let clock_bad () = Sys.time ()

let apply_cb f n = f n
let mixed_cb f n = if n > 0 then Config.present () else f n

let rec traverse f xs = match xs with [] -> true | x :: rest -> f x && traverse f rest
let trav_pure xs = traverse (fun s -> String.length s > 0) xs
let trav_fs xs = traverse (fun s -> Sys.file_exists s) xs
let trav_opaque cb xs = traverse cb xs
"""
    )

    for sym in [
        "Cases.shadowed", "Cases.unused_ref", "Cases.partial",
        "Cases.pure_even", "Cases.clock_now", "Cases.trav_pure",
    ]:
        res = prove(root, tool, sym)
        assert [(o["kind"], o["status"]) for o in res] == [("needs", "proved")], (sym, res)

    trav_fs = prove(root, tool, "Cases.trav_fs", fails=True)
    assert trav_fs[0]["status"] == "conflict" and trav_fs[0]["forbidden"] == ["filesystem"], trav_fs

    trav_op = prove(root, tool, "Cases.trav_opaque", fails=True)
    assert trav_op[0]["status"] == "unknown" and trav_op[0]["unknowns"], trav_op

    ping = prove(root, tool, "Cases.fs_ping", fails=True)
    assert ping[0]["status"] == "conflict" and ping[0]["forbidden"] == ["filesystem"], ping
    assert ping[0]["via"] == ["Cases.fs_pong -> Config.present -> Sys.file_exists"], ping

    clk = prove(root, tool, "Cases.clock_bad", fails=True)
    assert clk[0]["status"] == "conflict" and clk[0]["forbidden"] == ["clock"], clk

    cb = prove(root, tool, "Cases.apply_cb", fails=True)
    assert cb[0]["status"] == "unknown" and cb[0]["unknowns"], cb

    mixed = prove(root, tool, "Cases.mixed_cb", fails=True)
    assert mixed[0]["status"] == "conflict" and mixed[0]["forbidden"] == ["filesystem"], mixed
    assert mixed[0]["via"] == ["Config.present -> Sys.file_exists"], mixed
    assert mixed[0]["unknowns"], mixed


with tempfile.TemporaryDirectory(prefix="ocpkg-capabilities-test-") as tmp:
    check(Path(sys.argv[1]).resolve(), Path(tmp))
