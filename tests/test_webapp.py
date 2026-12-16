"""Flask API integration tests for the BAPTA v2.0 local web app."""

from __future__ import annotations

import time
from pathlib import Path

from bapta.web import create_app

ROOT = Path(__file__).resolve().parent.parent


def test_webapp_preflight_run_qc_and_delete(tmp_path: Path):
    """Full lifecycle through HTTP API: bootstrap -> preflight -> run -> QC exclude -> rebuild -> delete."""
    flask_app = create_app(results_dir=tmp_path / "results")
    client = flask_app.test_client()

    # Shell & bootstrap
    assert client.get("/").status_code == 200
    assert client.get("/ui/icon.png").status_code == 200
    boot = client.get("/api/bootstrap").get_json()
    assert boot["version"] == "2.0.0"
    assert len(boot["demo_folders"]) == 2

    # Pre-flight on one single demo folder (3 GP paced files -> super fast!)
    payload = {
        "data_path": str(ROOT / "demo_data/paced/gp_paced"),
        "recording_mode": "paced",
        "file_format": ".abf",
        "apd_values": [30, 50, 90],
        "sweeps": 5,
        "sweeps_sd": 30,
        "generate_plots": True,
        "generate_report": True,
    }
    pf = client.post("/api/preflight", json=payload)
    assert pf.status_code == 200
    pf_data = pf.get_json()
    assert pf_data["n_ok"] == 3
    assert pf_data["can_start"] is True

    # Start background run and wait for completion
    started = client.post("/api/runs", json=payload)
    assert started.status_code == 200
    run_name = started.get_json()["run_name"]

    detail = None
    for _ in range(120):
        resp = client.get(f"/api/runs/{run_name}")
        assert resp.status_code == 200
        detail = resp.get_json()
        if detail["state"] != "running":
            break
        time.sleep(0.2)

    assert detail is not None
    assert detail["state"] == "done"
    assert detail["has_pdf"] is True
    assert detail["has_html"] is True
    assert len(detail["qc_state"]["recordings"]) == 3

    # Serve generated PDF report and image safely
    assert client.get(f"/api/runs/{run_name}/file/report.pdf").status_code == 200
    # Path traversal blocked
    assert client.get(f"/api/runs/{run_name}/file/../../app.py").status_code in (400, 404)

    # Toggle QC exclusion + rebuild
    first_id = detail["qc_state"]["recordings"][0]["id"]
    qc_resp = client.post(
        f"/api/runs/{run_name}/qc",
        json={"id": first_id, "excluded": True, "note": "Noisy"},
    )
    assert qc_resp.status_code == 200
    assert qc_resp.get_json()["needs_rebuild"] is True

    rb = client.post(f"/api/runs/{run_name}/rebuild")
    assert rb.status_code == 200
    rb_data = rb.get_json()
    assert rb_data["needs_rebuild"] is False
    assert rb_data["condition_summary"][0]["n"] == 2

    # Delete run cleanly
    dl = client.delete(f"/api/runs/{run_name}")
    assert dl.status_code == 200
    assert client.get(f"/api/runs/{run_name}").status_code == 404
