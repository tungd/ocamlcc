"""A callee's requirements apply to ordinary, unannotated direct callers."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(prefix="ocpkg-call-sites-") as tmp:
    root = Path(tmp)
    src = root / "src"
    src.mkdir()
    (root / "ocpkg.mod").write_text("module calls\nkind static\nsource src\n")

    def cli(*args, fails=False):
        result = subprocess.run(
            [tool, *args], cwd=root, text=True, capture_output=True, timeout=180,
            env=dict(os.environ, OCPKG_CACHE=str(root / "cache")))
        assert result.returncode == int(fails), (args, result.stdout, result.stderr)
        return result.stdout

    (src / "divisor.mli").write_text("""val quotient : int -> int -> int
(*@ r = quotient n d requires d <> 0 *)
""")
    (src / "divisor.ml").write_text("let quotient n d = n / d\n")
    caller = src / "caller.ml"
    caller.write_text("""let safe x = if x = 0 then 0 else Divisor.quotient 1 x
let unsafe x = Divisor.quotient 1 x
let zero = Divisor.quotient 1 0
""")
    cli("tidy")
    warnings = json.loads(cli("check", "--json"))["diagnostics"]
    errors = [d for d in warnings if d.get("code") == "verification"]
    assert [d["location"]["start"]["line"] for d in errors] == [2, 3], errors
    assert all("Divisor.quotient" in d["message"] for d in errors), errors
    assert "x=0" in errors[0]["message"]
    cli("build", "--verification", "error", fails=True)
    cli("build", "--verification", "off")
    checks = json.loads(cli("prove", "Caller.safe", "--json"))["obligations"]
    assert [(c["kind"], c["status"]) for c in checks] == [("call requires", "proved")]
    caller.write_text("let safe x = x <> 0 && Divisor.quotient 1 x = 0\n")
    cli("check", "--verification", "error")
    cli("build", "--verification", "error")

    # A path dependency can be the only place with a contract.
    dep = root / "dependency"
    dep.mkdir()
    for suffix in [".mli", ".ml"]:
        (src / ("divisor" + suffix)).rename(dep / ("divisor" + suffix))
    (dep / "ocpkg.mod").write_text("module divisor\nkind static\nsource .\n")
    (root / "ocpkg.mod").write_text(
        "module calls\nkind static\nsource src\npath divisor => ./dependency\n")
    caller.write_text("let quotient d = Divisor.quotient 20 d\n")
    cli("tidy")
    cli("check", "--verification", "error", fails=True)
    cli("build", "--verification", "error", fails=True)
    checks = json.loads(cli("prove", "Caller.quotient", "--json", fails=True))["obligations"]
    assert checks[0]["inputs"] == {"d": "0"}, checks
    caller.write_text("let quotient d = if d = 0 then 0 else Divisor.quotient 20 d\n")
    cli("check", "--verification", "error")

    # Separate definitions with the same name must never share verdicts.
    caller.write_text("""let quotient d = if d = 0 then 0 else Divisor.quotient 20 d
let first = quotient
let quotient d = Divisor.quotient 20 d
""")
    warnings = json.loads(cli("check", "--json"))["diagnostics"]
    assert any(d.get("code") == "verification" and d["location"]["start"]["line"] == 3
               and "d=0" in d["message"] for d in warnings), warnings

    # Unrelated output after the last call cannot obscure a violation.
    caller.write_text("""let run d =
  let n = Divisor.quotient 20 d in
  print_int n
""")
    checks = json.loads(cli("prove", "Caller.run", "--json", fails=True))["obligations"]
    assert checks[0]["inputs"] == {"d": "0"}, checks
    caller.write_text(caller.read_text().replace("20 d", "d 4"))
    cli("check", "--verification", "error")

    # I/O and a local loop are outside the pure body fragment. The
    # requirement can still follow just from a length or an enclosing guard.
    (dep / "divisor.mli").write_text("""val available : int -> int -> bool
(*@ r = available used capacity requires capacity >= 0 ensures r = (used <= capacity) *)
""")
    (dep / "divisor.ml").write_text("let available used capacity = used <= capacity\n")
    caller.write_text("""let write out buf =
  let len = Bytes.length buf in
  let rec loop off =
    if Divisor.available off len then (output_byte out off; loop (off + 1))
  in loop 0
module Worker = struct
  let read buffer size =
    let available = Buffer.length buffer in
    if available >= 4 then ignore (Divisor.available size available)
end
""")
    for symbol in ("Caller.write", "Caller.Worker.read"):
        checks = json.loads(cli("prove", symbol, "--json"))["obligations"]
        assert [(c["kind"], c["status"]) for c in checks] == [("call requires", "proved")], checks
    cli("check", "--verification", "error")
    caller.write_text(caller.read_text().replace("if available >= 4", "if size >= 4"))
    nested = json.loads(cli("prove", "Caller.Worker.read", "--json", fails=True))["obligations"]
    assert nested[0]["status"] == "unsupported" and nested[0]["inputs"] == {}, nested
    caller.write_text("""let bad out buf =
  let len = Bytes.length buf in
  output_byte out 0;
  ignore (Divisor.available 1 len);
  ignore (Divisor.available 1 (len - 1))
""")
    checks = json.loads(cli("prove", "Caller.bad", "--json", fails=True))["obligations"]
    assert [c["status"] for c in checks] == ["proved", "unsupported"], checks
