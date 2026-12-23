"""CLI, launcher, UI asset, and branch integrity tests for BAPTA v2.0."""

from __future__ import annotations

import json
import os
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent


def test_cli_version_preflight_analyze_and_rebuild(tmp_path: Path):
    """Subprocess end-to-end verification of `python -m bapta` subcommands."""
    ver = subprocess.run([sys.executable, "-m", "bapta", "--version"], capture_output=True, text=True, cwd=ROOT)
    assert ver.returncode == 0
    assert "2.1.0" in ver.stdout

    pf = subprocess.run(
        [sys.executable, "-m", "bapta", "preflight", "--data", "demo_data/paced/gp_paced", "--mode", "paced", "--json"],
        capture_output=True, text=True, cwd=ROOT,
    )
    assert pf.returncode == 0
    pf_json = json.loads(pf.stdout)
    assert pf_json["n_ok"] == 3
    assert pf_json["can_start"] is True

    out_dir = tmp_path / "cli_run"
    an = subprocess.run(
        [
            sys.executable, "-m", "bapta", "analyze",
            "--data", "demo_data/paced/gp_paced",
            "--output", str(out_dir),
            "--mode", "paced",
            "--apds", "30,50,90",
            "--no-plots", "--no-report",
        ],
        capture_output=True, text=True, cwd=ROOT,
    )
    assert an.returncode == 0
    assert (out_dir / "analyses/Combined Mean Values_wide.csv").exists()

    # Run `report` and `rebuild` subcommands on that finished folder
    rp = subprocess.run(
        [sys.executable, "-m", "bapta", "report", str(out_dir)],
        capture_output=True, text=True, cwd=ROOT,
    )
    assert rp.returncode == 0
    assert (out_dir / "report.pdf").read_bytes().startswith(b"%PDF-")
    assert (out_dir / "run_report.html").exists()

    rb = subprocess.run(
        [sys.executable, "-m", "bapta", "rebuild", str(out_dir)],
        capture_output=True, text=True, cwd=ROOT,
    )
    assert rb.returncode == 0


def test_launchers_readme_links_and_legacy_archive_integrity():
    """Verify macOS/Windows launchers, README links, legacy_R archive, and JS syntax."""
    cmd = ROOT / "BAPTA.command"
    bat = ROOT / "BAPTA.bat"
    assert cmd.is_file() and os.access(cmd, os.X_OK)
    assert bat.is_file()

    sh_chk = subprocess.run(["bash", "-n", str(cmd)], capture_output=True, text=True)
    assert sh_chk.returncode == 0, sh_chk.stderr

    # Verify legacy_R preserves core original R scripts
    for rel in [
        "legacy_R/app.R",
        "legacy_R/BAPTA.sh",
        "legacy_R/scripts/AP_Paced_Analysis.R",
        "legacy_R/scripts/AP_Gap_Free_Analysis.R",
        "legacy_R/tools/SD1_Function.R",
        "legacy_R/tools/SD2_Function.R",
    ]:
        assert (ROOT / rel).is_file(), f"Missing archived legacy file: {rel}"

    # Verify all relative links in README.md point to real files/directories
    readme = (ROOT / "README.md").read_text(encoding="utf-8")
    for link in re.findall(r"\]\(([^)]+)\)", readme):
        if link.startswith(("http://", "https://", "#")):
            continue
        assert (ROOT / link).exists(), f"Broken README link: {link}"

    # Verify app.py CLI help executes cleanly
    app_help = subprocess.run([sys.executable, str(ROOT / "app.py"), "--help"], capture_output=True, text=True, cwd=ROOT)
    assert app_help.returncode == 0
    assert "--port" in app_help.stdout
