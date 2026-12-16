"""Tests for data loading (ABF v1/v2, CSV, TXT), pre-flight validation, and 5-species manuscript integrity."""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from bapta.analysis import analyze_paced_recording, analyze_spontaneous_recording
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


def test_manual_stim_end_override_and_channel_bounds():
    """Manual stim_end_ms overrides ABF header; out-of-range channel fails cleanly."""
    cfg_manual = AnalysisConfig(recording_mode=RecordingMode.PACED, stim_end_ms=25.5)
    gp = load_paced_recording(ROOT / "demo_data/paced/gp_paced/18d03015.abf", "gp_paced", cfg_manual)
    assert gp.stim_source == "manual"
    assert gp.stim_end_ms == pytest.approx(25.5)

    cfg_bad_ch = AnalysisConfig(
        data_path=ROOT / "demo_data/paced/gp_paced",
        recording_mode=RecordingMode.PACED,
        channel=5,
    )
    pf = run_preflight(cfg_bad_ch)
    assert pf.n_failed == 3
    assert not pf.can_start
    with pytest.raises(ValueError, match="channel"):
        load_paced_recording(ROOT / "demo_data/paced/gp_paced/18d03015.abf", "gp_paced", cfg_bad_ch)


def test_csv_and_txt_importers_with_header_and_units(tmp_path: Path):
    """CSV/TXT loader handles headers, semicolons, tabs, and s/ms conversion without crashing."""
    t_s = np.arange(0.0, 0.2, 0.001)
    s1 = -80.0 + 100.0 * np.exp(-((t_s - 0.02) / 0.01) ** 2)
    s2 = s1 - 1.0

    p_dir = tmp_path / "paced_csv"
    p_dir.mkdir()
    csv_file = p_dir / "cell1.csv"
    pd.DataFrame({"Time_s": t_s, "Sweep1": s1, "Sweep2": s2}).to_csv(csv_file, sep=";", index=False)

    cfg_p = AnalysisConfig(recording_mode=RecordingMode.PACED, file_format=FileFormat.CSV, time_unit="s")
    rec_p = load_paced_recording(csv_file, "paced_csv", cfg_p)
    assert rec_p.n_sweeps == 2
    assert rec_p.si_ms == pytest.approx(1.0)
    assert rec_p.time_ms[-1] > 190.0

    txt_file = p_dir / "spont.txt"
    pd.DataFrame({0: t_s * 1000.0, 1: s1}).to_csv(txt_file, sep="\t", index=False, header=False)
    cfg_s = AnalysisConfig(recording_mode=RecordingMode.SPONTANEOUS, file_format=FileFormat.TXT, time_unit="ms")
    rec_s = load_spontaneous_recording(txt_file, "paced_csv", cfg_s)
    assert rec_s.si_ms == pytest.approx(1.0)
    assert rec_s.n_points == len(t_s)


def test_preflight_detects_mode_mismatch_and_corrupted_file(tmp_path: Path):
    """Pre-flight flags mode mismatch and corrupted ABF files without crashing."""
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

    bad_dir = tmp_path / "corrupt_cond"
    bad_dir.mkdir()
    (bad_dir / "broken.abf").write_bytes(b"NOT_A_VALID_ABF_FILE")
    pf_bad = run_preflight(AnalysisConfig(data_path=tmp_path, file_format=FileFormat.ABF))
    assert pf_bad.n_total == 1
    assert pf_bad.n_failed == 1
    assert not pf_bad.can_start


def test_discover_direct_single_folder():
    """Selecting a single condition folder directly discovers its recordings cleanly."""
    found = discover_recordings(ROOT / "demo_data/paced/gp_paced", FileFormat.ABF)
    assert len(found) == 3
    assert all(f.condition == "gp_paced" for f in found)


@pytest.mark.skipif(not (ROOT / "manuscript/raw_data").is_dir(), reason="manuscript/raw_data not present")
def test_manuscript_five_species_regression():
    """Regression test across real manuscript recordings covering 50 kHz GP and 14 ms-pulse human atrial CMs."""
    cfg_p = AnalysisConfig(recording_mode=RecordingMode.PACED, file_format=FileFormat.ABF, apd_values=(10, 30, 50, 70, 90))

    # Human atrial (long 14 ms stimulus step where AP peaks before stim_end)
    ha_path = ROOT / "manuscript/raw_data/human_atrial/HS_Atrial_Tyr_0.5Hz/14116029.abf"
    if ha_path.exists():
        res_ha = analyze_paced_recording(load_paced_recording(ha_path, "HS_Atrial", cfg_p), cfg_p)
        assert res_ha.summary["Peak (mV)"] > 20.0
        assert res_ha.summary["dV/dt max (V/s)"] > 20.0
        assert res_ha.summary["APD 90 (ms)"] > 150.0

    # Guinea pig 50 kHz (must not pick up -180 V/s ADC noise or late-diastolic spike)
    gp50_path = ROOT / "manuscript/raw_data/GP/GP_CTRL_Tyr_0.5Hz/17n30007.abf"
    if gp50_path.exists():
        res_gp = analyze_paced_recording(load_paced_recording(gp50_path, "GP_50k", cfg_p), cfg_p)
        assert -12.0 < res_gp.summary["Negative dV/dt max (V/s)"] < -2.0
        assert res_gp.summary["dV/dt max (V/s)"] > 200.0

    # Mouse nodal spontaneous
    san_path = ROOT / "manuscript/raw_data/mouse_nodal/MM_SAN_CTRL_100nM.ISO_Spont/C1 2019_06_06_0000 Iso 100nM.abf"
    if san_path.exists():
        cfg_s = AnalysisConfig(recording_mode=RecordingMode.SPONTANEOUS, file_format=FileFormat.ABF)
        res_san = analyze_spontaneous_recording(load_spontaneous_recording(san_path, "MM_SAN", cfg_s), cfg_s)
        assert res_san.summary["APA (mV)"] > 70.0
        assert res_san.summary["Frequency (Hz)"] > 2.0
