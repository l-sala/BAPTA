"""End-to-end integration tests on real patch-clamp demo datasets, edge cases, and reports."""

from __future__ import annotations

import json
import shutil
import threading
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

    wide_p = out_dir / "analyses/Combined Mean Values_wide.csv"
    long_p = out_dir / "analyses/Combined Mean Values.csv"
    pdf_p = out_dir / "report.pdf"
    html_p = out_dir / "run_report.html"
    assert wide_p.exists() and long_p.exists()
    assert (out_dir / "plots/summary_overview.png").exists()
    assert (out_dir / "plots/summary_overview.pdf").exists()
    assert html_p.exists()
    assert pdf_p.exists() and pdf_p.read_bytes().startswith(b"%PDF-")

    df_wide = pd.read_csv(wide_p)
    assert len(df_wide) == 8
    assert "Triangulation (ms)" in df_wide.columns
    assert "TTP (ms)" in df_wide.columns
    # Verify unequal condition token counts (2 vs 3) padded without NaN errors in long melt
    df_long = pd.read_csv(long_p)
    assert not df_long.empty

    # Rat ABF v1.6 peaks must be true positive peaks (> +40 mV, NOT v1.0's broken -50 mV!)
    rat_rows = df_wide[df_wide["Folder"] == "rat_paced_1Hz"]
    assert len(rat_rows) == 2
    assert (rat_rows["Peak (mV)"] > 40.0).all()
    assert (rat_rows["APA (mV)"] > 110.0).all()

    # GP 18d03019 -dV/dt_max must be true repolarization (~ -3.6 V/s, NOT v1.0's -126 V/s artifact!)
    gp19 = df_wide[df_wide["File Name"].astype(str) == "18d03019"].iloc[0]
    assert -10.0 < gp19["Negative dV/dt max (V/s)"] < -1.0
    assert 1.0 < gp19["SD2 (ms)"] < 10.0

    # Manual QC exclusion + HTML injection escaping check + rebuild
    qc_p = out_dir / "qc_state.json"
    qc = json.loads(qc_p.read_text(encoding="utf-8"))
    qc["recordings"][0]["excluded"] = True
    qc["recordings"][0]["note"] = "<script>alert('xss')</script>"
    qc_p.write_text(json.dumps(qc, indent=2), encoding="utf-8")

    rebuild_run_outputs(out_dir)
    df_wide_after = pd.read_csv(wide_p)
    assert len(df_wide_after) == 7
    assert pdf_p.stat().st_size > 10_000
    html_text = html_p.read_text(encoding="utf-8")
    assert "<script>alert" not in html_text

    # Exclude ALL recordings and verify rebuild does not crash on empty active set
    qc2 = json.loads(qc_p.read_text(encoding="utf-8"))
    for rec in qc2["recordings"]:
        rec["excluded"] = True
    qc_p.write_text(json.dumps(qc2, indent=2), encoding="utf-8")
    rebuild_run_outputs(out_dir)
    assert pdf_p.read_bytes().startswith(b"%PDF-")
    assert html_p.exists()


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
    assert (out_dir / "report.pdf").read_bytes().startswith(b"%PDF-")
    assert (out_dir / "run_report.html").exists()


def test_mixed_valid_corrupt_heterogeneous_rates_and_cancel(tmp_path: Path):
    """Verify mixed valid+corrupt batch, heterogeneous sampling-rate alignment (5k+10k), and cancellation."""
    mix_dir = tmp_path / "mixed_data" / "mixed_rates"
    mix_dir.mkdir(parents=True)
    shutil.copy(ROOT / "demo_data/paced/gp_paced/18d03015.abf", mix_dir / "a_5khz.abf")
    shutil.copy(ROOT / "demo_data/paced/rat_paced_1Hz/18711049.abf", mix_dir / "b_10khz.abf")
    (mix_dir / "c_corrupt.abf").write_bytes(b"CORRUPTED_BINARY_PAYLOAD")

    out_dir = tmp_path / "run_mixed"
    cfg = AnalysisConfig(
        data_path=tmp_path / "mixed_data",
        output_path=out_dir,
        recording_mode=RecordingMode.PACED,
        file_format=FileFormat.ABF,
        generate_plots=True,
        generate_report=True,
    )
    result = run_batch_analysis(cfg)
    info = result["run_info"]
    assert info["n_total"] == 3
    assert info["n_good"] == 2
    assert info["n_failed"] == 1
    assert (out_dir / "error/error.csv").exists()
    assert (out_dir / "error/mixed_rates/c_corrupt_ERROR.png").exists()

    # Heterogeneous 5 kHz + 10 kHz aligned representatives must both be present with aligned length
    aligned = pd.read_csv(out_dir / "analyses/mixed_rates/mixed_rates dV.dt & Ediast Aligned Representatives APs.csv")
    assert set(aligned.columns) == {"Time (ms)", "a_5khz", "b_10khz"}
    assert len(aligned) > 100

    # The table spans the longest recording; the shorter one is blank after its end
    combined = pd.read_csv(out_dir / "analyses/mixed_rates/mixed_rates Representatives APs.csv")
    ends = {}
    for stem in ("a_5khz", "b_10khz"):
        rep = pd.read_csv(out_dir / f"analyses/mixed_rates/Representative_Traces/{stem} Representative_Traces.csv")
        ends[stem] = rep.iloc[:, 0].max()
        last = combined.loc[combined[stem].notna(), "Time (ms)"].max()
        assert abs(last - ends[stem]) <= 0.2
    assert min(ends.values()) < max(ends.values())

    # Test cancellation mid-run
    cancel_ev = threading.Event()

    def _cancel_after_first(done: int, total: int, _msg: str, _entry):
        if done >= 1:
            cancel_ev.set()

    out_cancel = tmp_path / "run_cancel"
    cfg_c = AnalysisConfig(
        data_path=tmp_path / "mixed_data",
        output_path=out_cancel,
        recording_mode=RecordingMode.PACED,
        file_format=FileFormat.ABF,
        generate_plots=False,
        generate_report=False,
    )
    res_c = run_batch_analysis(cfg_c, progress_cb=_cancel_after_first, cancel_event=cancel_ev)
    assert res_c["run_info"]["cancelled"] is True
    assert res_c["run_info"]["n_processed"] == 1
