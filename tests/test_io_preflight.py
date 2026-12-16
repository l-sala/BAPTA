"""Tests for data loading (ABF v1/v2, CSV, TXT) and pre-flight validation."""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from bapta.config import AnalysisConfig, FileFormat, RecordingMode
from bapta.io import discover_recordings, load_paced_recording, load_spontaneous_recording
from bapta.preflight import run_preflight

ROOT = Path(__file__).resolve().parent.parent


def test_abf_v1_and_v2_stimulus_epoch_detection():
    """Verify pyabf epoch detection on both ABF v2.6 (GP/hiPSC) and ABF v1.6.4.9 (Rat)."""
    cfg = AnalysisConfig(recording_mode=RecordingMode.PACED, file_format=FileFormat.ABF)

    gp = load_paced_recording(ROOT / "demo_data/paced/gp_paced/18d03015.abf", "gp_paced", cfg)
    assert gp.stim_source == "abf_epochs_step"
    assert gp.stim_start_ms == pytest.approx(31.2)
    assert gp.stim_end_ms == pytest.approx(34.2)

    rat = load_paced_recording(ROOT / "demo_data/paced/rat_paced_1Hz/18711049.abf", "rat_paced_1Hz", cfg)
    assert rat.stim_source == "abf_epochs_v1"
    assert rat.stim_start_ms == pytest.approx(7.8)
    assert rat.stim_end_ms == pytest.approx(10.8)


def test_csv_and_txt_importers_with_header_and_units(tmp_path: Path):
    """CSV/TXT loader handles headers, semicolons, tabs, and s/ms conversion without crashing."""
    t_s = np.arange(0.0, 0.2, 0.001)
    s1 = -80.0 + 100.0 * np.exp(-((t_s - 0.02) / 0.01) ** 2)
    s2 = s1 - 1.0

    # Paced CSV with header and semicolon delimiter (seconds)
    p_dir = tmp_path / "paced_csv"
    p_dir.mkdir()
    csv_file = p_dir / "cell1.csv"
    pd.DataFrame({"Time_s": t_s, "Sweep1": s1, "Sweep2": s2}).to_csv(csv_file, sep=";", index=False)

    cfg_p = AnalysisConfig(recording_mode=RecordingMode.PACED, file_format=FileFormat.CSV, time_unit="s")
    rec_p = load_paced_recording(csv_file, "paced_csv", cfg_p)
    assert rec_p.n_sweeps == 2
    assert rec_p.si_ms == 1.0
    assert rec_p.time_ms[-1] > 190.0

    # Spontaneous TXT without header and tab delimiter (milliseconds)
    txt_file = p_dir / "spont.txt"
    pd.DataFrame({0: t_s * 1000.0, 1: s1}).to_csv(txt_file, sep="\t", index=False, header=False)
    cfg_s = AnalysisConfig(recording_mode=RecordingMode.SPONTANEOUS, file_format=FileFormat.TXT, time_unit="ms")
    rec_s = load_spontaneous_recording(txt_file, "paced_csv", cfg_s)
    assert rec_s.si_ms == 1.0
    assert rec_s.n_points == len(t_s)


def test_preflight_detects_mode_mismatch():
    """Pre-flight flags single-sweep spontaneous ABFs when Paced mode is selected."""
    cfg = AnalysisConfig(
        data_path=ROOT / "demo_data/spontaneous",
        recording_mode=RecordingMode.PACED,
        file_format=FileFormat.ABF,
    )
    pf = run_preflight(cfg)
    assert pf.n_total == 3
    assert pf.n_failed == 3
    assert not pf.can_start
    assert any("Spontaneous" in w for w in pf.global_warnings)


def test_discover_direct_single_folder():
    """Selecting a single condition folder directly discovers its recordings cleanly."""
    found = discover_recordings(ROOT / "demo_data/paced/gp_paced", FileFormat.ABF)
    assert len(found) == 3
    assert all(f.condition == "gp_paced" for f in found)
