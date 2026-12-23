"""Flask API and UI static asset integration tests for the BAPTA v2.0 local web app."""

from __future__ import annotations

import time
from pathlib import Path

from bapta.web import create_app

ROOT = Path(__file__).resolve().parent.parent


def test_ui_static_assets_and_error_handling(tmp_path: Path):
    """Every static UI asset resolves with 200; invalid API inputs return clean 400/404 errors."""
    flask_app = create_app(results_dir=tmp_path / "results")
    client = flask_app.test_client()

    for asset in ["/", "/ui/logo.jpg", "/ui/icon.png", "/ui/icon-32.png", "/ui/icon-180.png", "/ui/app.css", "/ui/app.js"]:
        resp = client.get(asset)
        assert resp.status_code == 200, f"Asset failed: {asset}"
        assert len(resp.data) > 0

    # Validation error paths
    assert client.post("/api/preflight", json={"data_path": ""}).status_code == 400
    assert client.post("/api/runs", json={"data_path": ""}).status_code == 400
    assert client.post("/api/runs", json={"data_path": str(tmp_path / "nonexistent")}).status_code == 400
    assert client.get("/api/runs/does_not_exist").status_code == 404
    assert client.delete("/api/runs/does_not_exist").status_code == 400
    assert client.post("/api/runs/does_not_exist/qc", json={"id": "x"}).status_code == 404
    assert client.post("/api/runs/does_not_exist/rebuild").status_code == 404


def test_webapp_preflight_run_qc_and_delete(tmp_path: Path):
    """Full lifecycle through HTTP API: bootstrap -> preflight -> run -> QC exclude/note -> rebuild -> delete."""
    flask_app = create_app(results_dir=tmp_path / "results")
    client = flask_app.test_client()

    boot = client.get("/api/bootstrap").get_json()
    assert boot["version"] == "2.1.0"
    assert len(boot["demo_folders"]) == 2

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

    # Serve generated PDF report & block path traversal
    pdf_resp = client.get(f"/api/runs/{run_name}/file/report.pdf")
    assert pdf_resp.status_code == 200
    assert pdf_resp.data.startswith(b"%PDF-")
    assert client.get(f"/api/runs/{run_name}/file/../../app.py").status_code in (400, 404)

    # Toggle QC exclusion + note + rebuild
    first_id = detail["qc_state"]["recordings"][0]["id"]
    qc_resp = client.post(
        f"/api/runs/{run_name}/qc",
        json={"id": first_id, "excluded": True, "note": "Noisy baseline"},
    )
    assert qc_resp.status_code == 200
    assert qc_resp.get_json()["needs_rebuild"] is True
    assert qc_resp.get_json()["recording"]["note"] == "Noisy baseline"

    rb = client.post(f"/api/runs/{run_name}/rebuild")
    assert rb.status_code == 200
    rb_data = rb.get_json()
    assert rb_data["needs_rebuild"] is False
    assert rb_data["condition_summary"][0]["n"] == 2

    # Runs listing includes it before delete, excludes after delete
    listed = client.get("/api/runs").get_json()["runs"]
    assert any(r["run_name"] == run_name for r in listed)

    dl = client.delete(f"/api/runs/{run_name}")
    assert dl.status_code == 200
    assert client.get(f"/api/runs/{run_name}").status_code == 404
