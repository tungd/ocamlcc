"""Workspace diagnostics must be available even when the program cannot link."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile

ocpkg = Path(sys.argv[1]).resolve()

with tempfile.TemporaryDirectory(prefix="ocpkg-check-") as tmp:
    root = Path(tmp)
    def cli(*args, status=0):
        run = subprocess.run([ocpkg, *args], cwd=root, text=True, capture_output=True,
                             env=dict(os.environ, OCPKG_JOBS="1", OCPKG_CACHE=str(root/"cache")),
                             timeout=180)
        assert run.returncode == status, (run.returncode, run.stdout, run.stderr)
        return run

    cli("init", "check-demo")
    main = root / "src/main.ml"
    main.write_text('external missing : unit -> int = "missing_link_symbol"\n'
                    'type action = Allow | Deny\n'
                    'let handle = function Allow -> missing ()\n')
    report = json.loads(cli("check", "--json").stdout)
    warning, = report["diagnostics"]
    assert warning["severity"] == "warning" and warning["code"] == "8", warning
    assert "Deny" in warning["message"] and warning["location"]["start"]["line"] == 3
    assert not list((root / ".ocpkg").rglob("*.o"))
    assert not (root / ".ocpkg/bin").exists()
    assert "Deny" in cli("check").stderr
    assert "Deny" in json.loads(cli("check", "--json").stdout)["diagnostics"][0]["message"]
    (root / "src/model.mli").write_text("val value : int\n")
    (root / "src/model.ml").write_text("let value = 1\n")
    main.write_text("let bad : string = Model.value\n")
    error, = json.loads(cli("check", "--json", status=1).stdout)["diagnostics"]
    assert error["severity"] == "error" and "int" in error["message"], error
    assert error["location"]["start"] == {"line": 1, "column": 19}
    main.write_text("let () = print_int Model.value\n")
    assert json.loads(cli("check", "--json").stdout) == {"diagnostics": []}
    assert not list((root / "src").rglob("*.cmi"))
    main.write_text("let value = )\n")
    error, = json.loads(cli("check", "--json", status=1).stdout)["diagnostics"]
    assert error["location"]["start"]["line"] == 1, error
