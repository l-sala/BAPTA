"""End-to-end integration tests on real patch-clamp demo datasets (paced & spontaneous)."""

from __future__ import annotations

import json
from pathlib import Path

import pandas as pd

from bapta.config import AnalysisConfig, FileFormat, RecordingMode
from bapta.pipeline import rebuild_run_outputs, run_batch_analysis

ROOT = Path(__file__).resolve().parent.parent


def test_paced_demo_end_to_end_and_qc_rebuild(tmp_path: Path):
    """Run full paced batch pipeline on demo_data/paced, verify outputs, then exclude a cell & rebuild."""
    out_dir = tmp_path / "run_paced"
    cfg = AnalysisConfig(
        data_path=ROOT / "demo_data/paced",
        output_path=out_dir,
        recording_mode=RecordingMode.PACED,
        file_format=FileFormat.ABF,
        apd_values=(10, 30, 50, 70, 90),
    )
    result = run_batch_analysis(cfg)
    info = result["run_info"]
    assert info["n_total"] == 8
    assert info["n_failed"] == 0
    assert info["n_good"] == 8

    # Check key output artifacts
    wide_p = out_dir / "analyses/Combined Mean Values_wide.csv"
    long_p = out_dir / "analyses/Combined Mean Values.csv"
    assert wide_p.exists()
    assert long_p.exists()
    assert (out_dir / "plots/summary_overview.png").exists()
    assert (out_dir / "plots/summary_overview.pdf").exists()
    assert (out_dir / "run_report.html").exists()
    assert (out_dir / "report.pdf").exists()

    df_wide = pd.read_csv(wide_p)
    assert len(df_wide) == 8
    assert "Triangulation (ms)" in df_wide.columns
    assert "TTP (ms)" in df_wide.columns

    # Verify the two rat ABF v1.6 recordings have true positive peaks (> +40 mV, NOT v1.0's broken -50 mV!)
    rat_rows = df_wide[df_wide["Folder"] == "rat_paced_1Hz"]
    assert len(rat_rows) == 2
    assert (rat_rows["Peak (mV)"] > 40.0).all()
    assert (rat_rows["APA (mV)"] > 110.0).all()

    # Verify -dV/dt_max on GP 18d03019 is true repolarization (~ -3.6 V/s, NOT v1.0's -126 V/s artifact!)
    gp19 = df_wide[df_wide["File Name"].astype(str) == "18d03019"].iloc[0]
    assert -10.0 < gp19["Negative dV/dt max (V/s)"] < -1.0
    assert 1.0 < gp19["SD2 (ms)"] < 10.0

    # Simulate manual QC exclusion of one recording and rebuild without re-analyzing raw ABFs
    qc_p = out_dir / "qc_state.json"
    qc = json.loads(qc_p.read_text(encoding="utf-8"))
    qc["recordings"][0]["excluded"] = True
    qc["recordings"][0]["note"] = "Test exclusion"
    qc_p.write_text(json.dumps(qc, indent=2), encoding="utf-8")

    rebuild_run_outputs(out_dir)
    df_wide_after = pd.read_csv(wide_p)
    assert len(df_wide_after) == 7
    assert (out_dir / "report.pdf").stat().st_size > 10_000


def test_spontaneous_demo_end_to_end(tmp_path: Path):
    """Run full spontaneous gap-free pipeline on demo_data/spontaneous (mouse SAN)."""
    out_dir = tmp_path / "run_spont"
    cfg = AnalysisConfig(
        data_path=ROOT / "demo_data/spontaneous",
        output_path=out_dir,
        recording_mode=RecordingMode.SPONTANEOUS,
        file_format=FileFormat.ABF,
        apd_values=(30, 50, 90),
    )
    result = run_batch_analysis(cfg)
    info = result["run_info"]
    assert info["n_total"] == 3
    assert info["n_failed"] == 0

    df_wide = pd.read_csv(out_dir / "analyses/Combined Mean Values_wide.csv")
    assert len(df_wide) == 3
    assert (df_wide["Frequency (Hz)"] > 1.5).all()
    assert (df_wide["APD 90 (ms)"] > 20.0).all()
    assert (out_dir / "report.pdf").exists()
    assert (out_dir / "run_report.html").exists()
