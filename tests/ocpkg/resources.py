"""Exercise resource/descriptor ownership proofs via ocpkg prove and region/alias/old() runtime checks via ocpkg run."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


def cli(root, tool, *args, cache, fails=False):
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


def prove(root, tool, sym, *extra, cache, fails=False):
    res = cli(root, tool, "prove", "--json", sym, *extra, cache=cache, fails=fails)
    return json.loads(res.stdout)


def check(tool, tmp_path):
    cache = tmp_path / "cache"
    ws = tmp_path / "ws"
    ws.mkdir()
    cli(ws, tool, "init", "resdemo", cache=cache)
    src = ws / "src"

    # 1. Static resource/descriptor lifecycle proofs via ocpkg prove --json and --compact (no Z3 needed).
    (src / "files.mli").write_text(
        """val open_fd : string -> in_channel
(*@ h = open_fd p opens {h} *)

val borrow_fd : in_channel -> string
(*@ s = borrow_fd h borrows {h} *)

val close_fd : in_channel -> unit
(*@ u = close_fd h closes {h} *)

val safe_transfer : string -> string
(*@ s = safe_transfer p borrows {} *)

val safe_try : string -> string
(*@ s = safe_try p borrows {} *)

val leak_exn : string -> string
(*@ s = leak_exn p borrows {} *)

val double_close : string -> unit
(*@ u = double_close p borrows {} *)

val escape_ref : string -> in_channel ref
(*@ r = escape_ref p borrows {} *)
"""
    )
    (src / "files.ml").write_text(
        """let open_fd p = open_in p
let borrow_fd h = input_line h
let close_fd h = close_in h

let safe_transfer p =
  let fd = open_fd p in
  Fun.protect ~finally:(fun () -> close_fd fd) (fun () -> borrow_fd fd)

let safe_try p =
  let fd = open_fd p in
  try
    let s = borrow_fd fd in
    close_fd fd;
    s
  with exn ->
    close_in_noerr fd;
    raise exn

let leak_exn p =
  let fd = open_fd p in
  let s = borrow_fd fd in
  close_fd fd;
  s

let double_close p =
  let fd = open_fd p in
  close_fd fd;
  close_fd fd

let escape_ref p =
  let fd = open_fd p in
  let r = ref fd in
  r
"""
    )

    for sym in ["Files.open_fd", "Files.borrow_fd", "Files.close_fd", "Files.safe_transfer", "Files.safe_try"]:
        data = prove(ws, tool, sym, cache=cache)
        obs = data["obligations"]
        assert len(obs) == 1 and obs[0]["kind"] == "resource" and obs[0]["status"] == "proved", (sym, obs)
        compact = cli(ws, tool, "prove", "--compact", sym, cache=cache).stdout.strip()
        assert sym in compact and "proved" in compact, compact

    expected_failures = [
        ("Files.leak_exn", "exceptional exit"),
        ("Files.double_close", "double close"),
        ("Files.escape_ref", "escapes via ref"),
    ]
    for sym, fragment in expected_failures:
        data = prove(ws, tool, sym, cache=cache, fails=True)
        obs = data["obligations"]
        assert len(obs) == 1 and obs[0]["kind"] == "resource" and obs[0]["status"] == "conflict", (sym, obs)
        assert fragment in obs[0]["reason"], (sym, obs)
        compact_err = subprocess.run(
            [str(tool), "prove", "--compact", sym],
            cwd=ws, text=True, capture_output=True,
            env=dict(os.environ, OCPKG_CACHE=str(cache), OCPKG_JOBS="1"),
            timeout=180,
        )
        assert compact_err.returncode != 0
        assert sym in compact_err.stdout and "conflict" in compact_err.stdout, compact_err.stdout

    # 2. Region write, Array.disjoint, and old(Array.get ...) runtime contract checks via ocpkg run!
    (src / "regions.mli").write_text(
        """val bump : int array -> int array -> int -> unit
(*@ r = bump dst src delta
    writes {dst}
    requires Array.length dst > 0 && Array.length src > 0 && Array.disjoint dst src
    ensures Array.get dst 0 = old (Array.get dst 0) + delta
    ensures Array.get src 0 = old (Array.get src 0) *)
"""
    )
    (src / "regions.ml").write_text(
        "let bump dst _src delta = dst.(0) <- dst.(0) + delta\n"
    )
    (src / "main.ml").write_text(
        """let () =
  let a = [| 10 |] in
  let b = [| 20 |] in
  Regions.bump a b 5;
  assert (a.(0) = 15);
  assert (b.(0) = 20);
  let aliased_caught =
    try Regions.bump a a 1; false
    with Invalid_argument _ -> true
  in
  assert aliased_caught;
  print_endline "regions-ok"
"""
    )
    run_out = cli(ws, tool, "run", "--contracts", cache=cache).stdout
    assert "regions-ok" in run_out, run_out


with tempfile.TemporaryDirectory(prefix="ocpkg-resources-test-") as tmp:
    check(Path(sys.argv[1]).resolve(), Path(tmp))
