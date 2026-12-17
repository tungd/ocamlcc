"""Exercise ARC memory telemetry primitives and application memory-lifetime report."""
import json
from pathlib import Path
import subprocess
import sys


ROOT = Path(__file__).resolve().parents[2]


def main():
    script = ROOT / "tools/memory-profile.py"
    result = subprocess.run(
        [sys.executable, str(script), "--json", "--runs", "2", "--iterations", "16", "--buf-kb", "128"],
        cwd=ROOT,
        text=True,
        capture_output=True,
        timeout=180,
        check=True,
    )
    report = json.loads(result.stdout)
    assert report["kind"] == "application_memory", report
    assert report["threads"] == 1 and report["allocator"] == "arc_slab_default", report
    assert "sampling_note" in report and "short peaks" in report["sampling_note"], report

    workloads = report["workloads"]
    assert set(workloads) == {"retained_slice", "copied_slice", "parse_discard", "foreign_buffer"}, workloads
    for name, entry in workloads.items():
        assert len(entry["runs"]) == 2, (name, entry)
        assert set(entry["spread"]) >= {
            "peak_arc_live_bytes", "peak_active_slabs", "peak_rss_bytes",
            "after_release_arc_live_bytes", "reuse_delta", "external_untracked_bytes",
        }, (name, entry["spread"])
        assert entry["spread"]["peak_rss_bytes"]["median"] > 0, (name, entry)

    retained = workloads["retained_slice"]["spread"]
    copied = workloads["copied_slice"]["spread"]
    assert retained["peak_arc_live_bytes"]["median"] > copied["peak_arc_live_bytes"]["median"] * 5, (
        retained, copied
    )
    # Dropping the retained slice reference frees the backing buffer back near baseline.
    for run in workloads["retained_slice"]["runs"]:
        assert run["after_release"]["arc_live_bytes"] <= run["before"]["arc_live_bytes"] + 4096, run

    parse_runs = workloads["parse_discard"]["runs"]
    assert workloads["parse_discard"]["spread"]["reuse_delta"]["median"] > 0, parse_runs
    for run in parse_runs:
        assert run["after_release"]["arc_live_bytes"] <= run["before"]["arc_live_bytes"] + 4096, run

    foreign = workloads["foreign_buffer"]
    assert any(r["external_allocation_detected"] for r in foreign["runs"]), foreign
    assert foreign["spread"]["external_untracked_bytes"]["median"] > 1024 * 1024, foreign


if __name__ == "__main__":
    main()
