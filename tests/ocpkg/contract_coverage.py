"""Verify catalog contract coverage reporting on the default snapshot."""
import json
import subprocess
import sys


result = subprocess.run(
    [sys.executable, "tools/contract-coverage.py", "--json"],
    capture_output=True,
    text=True,
    timeout=60,
    check=True,
)
report = json.loads(result.stdout)
summary = report["summary"]
by_name = {row["name"]: row for row in report["packages"]}

assert summary["total_recipes"] >= 95, summary
assert summary["ppx_count"] >= 5, summary
assert summary["inline_clause_total"] >= 1, summary
assert summary["sidecar_clause_total"] >= 1, summary

# Order-1 roster & controls:
arc = by_name["arc-unix"]
assert arc["ownership"] == "first-party" and arc["inline_clauses"] >= 1, arc
assert {"Unix.gettimeofday", "Unix.set_nonblock", "Unix.socket"} <= set(arc["inline_symbols"]), arc

h2 = by_name["nghttp2"]
assert h2["ownership"] == "first-party", h2
assert {"Nghttp2.create", "Nghttp2.destroy", "Nghttp2.write_slice"} <= set(h2["inline_symbols"]), h2

curl = by_name["curl"]
assert {"Curl.init", "Curl.cleanup", "Curl.Multi.add", "Curl.Multi.cleanup"} <= set(curl["sidecar_symbols"]), curl
sqlite = by_name["sqlite3"]
assert {"Sqlite3.prepare", "Sqlite3.step", "Sqlite3.finalize", "Sqlite3.column_name",
        "Sqlite3.column_decltype", "Sqlite3.bind_parameter_name", "Sqlite3.Backup.init",
        "Sqlite3.Backup.step", "Sqlite3.Backup.finish", "Sqlite3.Backup.remaining",
        "Sqlite3.Backup.pagecount"} <= set(sqlite["sidecar_symbols"]), sqlite
assert "Sqlite3.db_close" not in sqlite["sidecar_symbols"], sqlite
for pkg in (curl, sqlite):
    assert pkg["ownership"] == "vendored-third-party" and pkg["inline_clauses"] == 0, pkg

eqaf = by_name["eqaf"]
assert eqaf["ownership"] == "vendored-third-party" and eqaf["sidecar_clauses"] >= 1, eqaf
assert "Eqaf.bool_of_int" in eqaf["sidecar_symbols"], eqaf

crunch = by_name["crunch-unix"]
assert crunch["ownership"] == "first-party" and crunch["total_clauses"] == 0, crunch

stubs = by_name["alcotest-stubs"]
assert stubs["missing_interfaces"] is True and stubs["total_clauses"] == 0, stubs

text_out = subprocess.run(
    [sys.executable, "tools/contract-coverage.py"],
    capture_output=True,
    text=True,
    timeout=60,
    check=True,
).stdout
assert "arc-unix" in text_out and "eqaf" in text_out and "Missing .mli" in text_out, text_out
