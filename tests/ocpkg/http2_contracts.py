"""Check the actual HTTP/2 port even when the native linker is unavailable."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
port = Path(__file__).resolve().parents[2] / "packages/ports/nghttp2"
with tempfile.TemporaryDirectory(prefix="ocpkg-h2-contracts-") as tmp:
    root = Path(tmp)
    lib = root / "h2"
    src = root / "src"
    lib.mkdir()
    src.mkdir()

    def cli(cwd, *args, fails=False):
        p = subprocess.run([tool, *args], cwd=cwd, text=True, capture_output=True,
                           timeout=180, env=dict(os.environ, OCPKG_CACHE=str(root / "cache")))
        assert p.returncode == int(fails), (args, p.stdout, p.stderr)
        return p.stdout

    def prove(cwd, *args, fails=False):
        return json.loads(cli(cwd, "prove", "--json", *args, fails=fails))["obligations"]

    for name in ("nghttp2.ml", "nghttp2.mli"):
        shutil.copyfile(port / name, lib / name)
    (lib / "ocpkg.mod").write_text("module nghttp2\nkind static\nsource .\n")
    cli(lib, "tidy")
    contracts = prove(lib)
    assert all(o["status"] == "proved" for o in contracts), contracts
    assert {o["symbol"] for o in contracts} == {
        "Nghttp2." + name for name in (
            "create", "destroy", "recv", "next", "flush", "request", "respond",
            "consume", "write", "write_slice", "unsafe_borrow", "finish", "trailers",
            "reset", "goaway")
    }
    (root / "ocpkg.mod").write_text(
        "module client\nkind static\nsource src\npath nghttp2 => ./h2\n")
    (src / "session.mli").write_text("""val read : bytes -> int -> Nghttp2.event list
(*@ events = read buffer count borrows {} *)
val send : Nghttp2.t -> int -> bytes -> int -> int -> int
(*@ status = send session stream buffer off len borrows {session} *)
val closed : unit -> unit
(*@ u = closed arg borrows {} *)
val leak : bytes -> int -> unit
(*@ u = leak buffer count borrows {} *)
""")
    (src / "session.ml").write_text("""module H = Nghttp2
let read buffer count =
  let h = H.create ~max_streams:1 H.Server in
  Fun.protect ~finally:(fun () -> H.destroy h) (fun () ->
    ignore (H.next h);
    H.recv h buffer count)

let send h id buffer off len =
  ignore (H.respond h id [] ~has_body:true);
  H.write_slice h id buffer off len

let closed () =
  let h = H.create H.Client in
  H.destroy h;
  ignore (H.reset h 1)

let leak buffer count =
  let h = H.create H.Server in
  ignore (H.recv h buffer count);
  H.destroy h
""")
    cli(root, "tidy")
    findings = {o["symbol"]: o for o in prove(root, fails=True)}
    for key in ["Session.read", "Session.send"]:
        assert findings[key]["status"] == "proved", findings[key]
    for key, issue in [("Session.closed", "use after close"), ("Session.leak", "exceptional exit")]:
        assert issue in findings[key]["reason"], findings[key]

    # A caller cannot discharge its obligation with a broken library body.
    body = lib / "nghttp2.ml"
    original = body.read_text()
    for old, new, name in [
        ("handle = 0n then failwith", "handle <> 0n then failwith", "create"),
        ("destroy_raw t.handle", "ignore t.handle", "destroy"),
        ("step (handle t) (Some bytes)", "let () = destroy t in step (handle t) (Some bytes)", "recv"),
    ]:
        assert original.count(old) == 1
        body.write_text(original.replace(old, new))
        problem, = prove(root, "Session.read", fails=True)
        assert problem["status"] == "conflict" and "Nghttp2." + name in problem["reason"], problem
    body.write_text(original)
    repaired, = prove(root, "Session.read")
    assert repaired["status"] == "proved", repaired
    print("HTTP/2 sessions: checked native ownership, protected callers and rejected mutations")
