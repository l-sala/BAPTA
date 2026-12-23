"""Unit and edge-case tests for the BAPTA v2.0 core electrophysiological analysis engine."""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest

from bapta.analysis import (
    analyze_paced_recording,
    analyze_spontaneous_recording,
    compute_bvr,
    detect_ead,
    measure_single_ap,
    select_steady_state,
)
from bapta.config import AnalysisConfig, RecordingMode, SaveMode
from bapta.io import PacedRecording, SpontaneousRecording


def _make_synthetic_ap(
    t_ms: np.ndarray,
    ediast: float = -80.0,
    peak: float = 40.0,
    t_up_start: float = 20.0,
    t_peak: float = 22.0,
    apd50: float = 120.0,
    apd90: float = 200.0,
    stim_pulse: bool = False,
    ead_amp_mv: float = 0.0,
    phase1_notch_mv: float = 0.0,
) -> np.ndarray:
    """Build a piecewise-smooth synthetic cardiac AP with exact known parameters."""
    v = np.full_like(t_ms, ediast, dtype=float)
    apa = peak - ediast
    v50 = ediast + 0.50 * apa
    v90 = ediast + 0.10 * apa

    if stim_pulse:
        mask_stim = (t_ms >= 15.0) & (t_ms < 17.0)
        v[mask_stim] = ediast + 150.0  # huge +dV/dt at 15 ms and -dV/dt at 17 ms

    up = (t_ms >= t_up_start) & (t_ms <= t_peak)
    v[up] = ediast + apa * (t_ms[up] - t_up_start) / (t_peak - t_up_start)

    t50 = t_peak + apd50
    t90 = t_peak + apd90
    t_end = t90 + (t90 - t50) * 0.25

    p2 = (t_ms > t_peak) & (t_ms <= t50)
    v[p2] = peak - (peak - v50) * (t_ms[p2] - t_peak) / (t50 - t_peak)

    if phase1_notch_mv > 0:
        notch = -phase1_notch_mv * np.exp(-0.5 * ((t_ms - (t_peak + 5.0)) / 1.5) ** 2)
        v[p2] += notch[p2]

    p3 = (t_ms > t50) & (t_ms <= t90)
    v[p3] = v50 - (v50 - v90) * (t_ms[p3] - t50) / (t90 - t50)

    p4 = (t_ms > t90) & (t_ms <= t_end)
    v[p4] = v90 - (v90 - ediast) * (t_ms[p4] - t90) / (t_end - t90)

    if ead_amp_mv > 0:
        t_ead = t_peak + 0.72 * apd90
        ead = ead_amp_mv * np.exp(-0.5 * ((t_ms - t_ead) / 4.0) ** 2)
        v += ead

    return v


def test_exact_parameters_and_artifact_immunity():
    """Verify exact APD interpolation, TTP, Triangulation, and immunity to pacing artifacts."""
    si_ms = 0.2  # 5 kHz
    t = np.arange(0.0, 500.0, si_ms)
    v = _make_synthetic_ap(t, ediast=-80.0, peak=40.0, t_up_start=20.0, t_peak=22.0,
                           apd50=120.0, apd90=200.0, stim_pulse=True)

    cfg = AnalysisConfig(apd_values=(10, 30, 50, 70, 90))
    sweeps = np.column_stack([v] * 10)
    rec = PacedRecording(
        filepath=Path("synth.abf"),
        condition="test",
        time_ms=t,
        sweeps_mv=sweeps,
        si_ms=si_ms,
        stim_start_ms=15.0,
        stim_end_ms=17.4,
        stim_source="abf_epochs_step",
    )
    res = analyze_paced_recording(rec, cfg)
    s = res.summary

    assert s["Ediast (mV)"] == pytest.approx(-80.0, abs=0.05)
    assert s["Peak (mV)"] == pytest.approx(40.0, abs=0.05)
    assert s["APA (mV)"] == pytest.approx(120.0, abs=0.05)
    assert s["dV/dt max (V/s)"] == pytest.approx(60.0, abs=1.0)
    assert s["Negative dV/dt max (V/s)"] == pytest.approx(-0.6, abs=0.05)
    assert s["TTP (ms)"] == pytest.approx(1.8, abs=0.05)
    assert s["APD 50 (ms)"] == pytest.approx(120.0, abs=0.05)
    assert s["APD 90 (ms)"] == pytest.approx(200.0, abs=0.05)
    assert s["APD 30 (ms)"] == pytest.approx(72.0, abs=0.1)
    assert s["Triangulation (ms)"] == pytest.approx(128.0, abs=0.1)


def test_long_stimulus_pulse_ap_peaking_before_stim_end():
    """Long (>5 ms) current-injection protocol where AP peaks BEFORE stim_end (human atrial case)."""
    si_ms = 0.5  # 2 kHz
    t = np.arange(0.0, 600.0, si_ms)
    # 14 ms stimulus (65.5 .. 79.5 ms), AP upstroke fires at 74 .. 78 ms -> peak at 78 ms (< 79.5 ms!)
    v = _make_synthetic_ap(t, ediast=-82.0, peak=28.0, t_up_start=74.0, t_peak=78.0,
                           apd50=90.0, apd90=220.0)
    rec = PacedRecording(
        filepath=Path("atrial.abf"),
        condition="HS_Atrial",
        time_ms=t,
        sweeps_mv=np.column_stack([v] * 8),
        si_ms=si_ms,
        stim_start_ms=65.5,
        stim_end_ms=79.5,
        stim_source="abf_epochs_step",
    )
    cfg = AnalysisConfig(apd_values=(30, 50, 90), sweeps=5, sweeps_sd=8)
    res = analyze_paced_recording(rec, cfg)
    s = res.summary
    # True slope = 110 mV / 4 ms = 27.5 V/s (must NOT return negative/zero!)
    assert s["Peak (mV)"] == pytest.approx(28.0, abs=0.2)
    assert s["dV/dt max (V/s)"] == pytest.approx(27.5, abs=1.0)
    assert s["APD 90 (ms)"] == pytest.approx(220.0, abs=0.5)


def test_high_sampling_rate_50khz_neg_dvdt_and_late_glitch_immunity():
    """At 50 kHz with ADC noise + late-diastolic glitch, -dV/dt_max stays accurate."""
    rng = np.random.default_rng(42)
    si_ms = 0.02  # 50 kHz
    t = np.arange(0.0, 1200.0, si_ms)
    # True Phase 3 slope = (-48 mV) / (12 ms) = -4.0 V/s
    v = _make_synthetic_ap(t, ediast=-80.0, peak=40.0, t_up_start=35.0, t_peak=35.5,
                           apd50=140.0, apd90=152.0)
    v_noisy = v + rng.normal(0.0, 0.25, size=len(v))
    # Inject a huge late-diastolic artifact spike at 900 ms (long after AP ended)
    idx_glitch = int(900.0 / si_ms)
    v_noisy[idx_glitch : idx_glitch + 2] -= 15.0

    rec = PacedRecording(
        filepath=Path("gp50k.abf"),
        condition="GP_50k",
        time_ms=t,
        sweeps_mv=np.column_stack([v_noisy] * 6),
        si_ms=si_ms,
        stim_start_ms=31.2,
        stim_end_ms=34.2,
        stim_source="abf_epochs_step",
    )
    cfg = AnalysisConfig(apd_values=(30, 90), sweeps=5, sweeps_sd=6)
    res = analyze_paced_recording(rec, cfg)
    neg_dv = res.summary["Negative dV/dt max (V/s)"]
    assert -6.0 < neg_dv < -2.5  # near true -4.0 V/s, NOT -750 V/s glitch or -50 V/s noise!


def test_savgol_derivative_filter_matches_raw():
    """Savitzky-Golay derivative filter returns accurate dV/dt_max and -dV/dt_max."""
    si_ms = 0.2
    t = np.arange(0.0, 400.0, si_ms)
    v = _make_synthetic_ap(t, ediast=-80.0, peak=40.0, t_up_start=20.0, t_peak=22.0,
                           apd50=100.0, apd90=160.0)
    rec = PacedRecording(
        filepath=Path("sg.abf"), condition="sg", time_ms=t,
        sweeps_mv=np.column_stack([v] * 6), si_ms=si_ms,
        stim_start_ms=15.0, stim_end_ms=18.0, stim_source="abf_epochs_step",
    )
    res_raw = analyze_paced_recording(rec, AnalysisConfig(dvdt_filter="none"))
    res_sg = analyze_paced_recording(rec, AnalysisConfig(dvdt_filter="savgol"))
    assert res_sg.summary["dV/dt max (V/s)"] == pytest.approx(res_raw.summary["dV/dt max (V/s)"], rel=0.12)
    assert res_sg.summary["Negative dV/dt max (V/s)"] == pytest.approx(res_raw.summary["Negative dV/dt max (V/s)"], rel=0.12)


def test_incomplete_repolarization_flagged_as_review():
    """A beat failing to repolarize to 90% reports NaN APD90 and triggers review QC status."""
    si_ms = 0.5
    t = np.arange(0.0, 200.0, si_ms)
    v = np.full_like(t, -80.0)
    v[t >= 20.0] = -10.0  # stuck depolarized, never repolarizes back to -68 mV
    v[(t >= 20.0) & (t < 24.0)] = 35.0

    rec = PacedRecording(
        filepath=Path("stuck.abf"), condition="stuck", time_ms=t,
        sweeps_mv=np.column_stack([v] * 6), si_ms=si_ms,
        stim_start_ms=15.0, stim_end_ms=18.0, stim_source="abf_epochs_step",
    )
    res = analyze_paced_recording(rec, AnalysisConfig(sweeps=5, sweeps_sd=6))
    assert res.qc_status == "review"
    assert any("Incomplete repolarization" in w for w in res.qc_warnings)
    assert np.isnan(res.summary["APD 90 (ms)"])
    assert np.isnan(res.summary["Triangulation (ms)"])


def test_sd1_and_sd2_exact_heijman_formula_and_edge_cases():
    """Verify SD1/SD2 exact Heijman et al. (2013) formula, constant zero-variance, and n=2 edge case."""
    apds = np.arange(100.0, 162.0, 2.0)  # 31 beats -> K = 30 pairs
    assert len(apds) == 31

    t = np.arange(0.0, 300.0, 0.5)
    cfg = AnalysisConfig(apd_values=(30, 90))
    beats = []
    for i, apd90 in enumerate(apds, start=1):
        v = _make_synthetic_ap(t, apd50=apd90 * 0.5, apd90=apd90)
        beats.append(measure_single_ap(i, t, v, -80.0, int(np.argmax(v)), cfg))

    bvr = compute_bvr(beats, [b.sweep for b in beats])
    k = 30
    expected_sd1 = np.sum(np.abs(apds[1:] - apds[:-1])) / (k * math.sqrt(2.0))
    expected_sd2 = np.sum(np.abs(apds[:-1] + apds[1:] - 2.0 * np.mean(apds))) / (k * math.sqrt(2.0))

    assert bvr.n_pairs == 30
    assert bvr.sd1_ms == pytest.approx(expected_sd1, rel=1e-2)
    assert bvr.sd2_ms == pytest.approx(expected_sd2, rel=1e-2)
    assert bvr.sd2_ms > 15.0
    assert bvr.sd1_sd2_ratio == pytest.approx(expected_sd1 / expected_sd2, rel=1e-2)

    # Zero-variance constant APDs: SD1 == 0, SD2 == 0, ratio == NaN (no ZeroDivisionError)
    const_v = _make_synthetic_ap(t, apd50=75.0, apd90=150.0)
    const_beats = [measure_single_ap(i, t, const_v, -80.0, int(np.argmax(const_v)), cfg) for i in range(1, 6)]
    bvr_const = compute_bvr(const_beats, [1, 2, 3, 4, 5])
    assert bvr_const.sd1_ms == pytest.approx(0.0, abs=1e-9)
    assert bvr_const.sd2_ms == pytest.approx(0.0, abs=1e-9)
    assert np.isnan(bvr_const.sd1_sd2_ratio)

    # Minimal 2 beats -> 1 pair
    bvr_2 = compute_bvr(beats[:2], [1, 2])
    assert bvr_2.n_pairs == 1
    assert np.isfinite(bvr_2.sd1_ms)


def test_bvr_does_not_pair_beats_across_a_missing_sweep():
    """Sweeps 1, 2, 3, 5, 6 give 3 adjacent pairs: 3 and 5 are not consecutive beats."""
    t = np.arange(0.0, 300.0, 0.5)
    cfg = AnalysisConfig(apd_values=(30, 90))
    apds = {1: 100.0, 2: 102.0, 3: 104.0, 5: 150.0, 6: 152.0}
    beats = []
    for sweep, apd90 in apds.items():
        v = _make_synthetic_ap(t, apd50=apd90 * 0.5, apd90=apd90)
        beats.append(measure_single_ap(sweep, t, v, -80.0, int(np.argmax(v)), cfg))

    bvr = compute_bvr(beats, list(apds))
    assert bvr.n_pairs == 3
    # Every adjacent pair differs by 2 ms; the 46 ms jump across the gap must not count
    assert bvr.sd1_ms == pytest.approx(2.0 / math.sqrt(2.0), rel=0.05)

    isolated = compute_bvr([beats[0], beats[2]], [1, 3])
    assert isolated.n_pairs == 0
    assert np.isnan(isolated.sd1_ms)


def test_alternate_sweeps_without_ap_are_flagged():
    """With 2:1 capture no two beats are adjacent: SD1/SD2 are blank and the cell needs review."""
    t = np.arange(0.0, 400.0, 0.2)
    ap = _make_synthetic_ap(t)
    silent = np.full_like(t, -80.0)
    rec = PacedRecording(
        filepath=Path("alternate.abf"), condition="c", time_ms=t,
        sweeps_mv=np.column_stack([ap, silent] * 10), si_ms=0.2,
        stim_start_ms=15.0, stim_end_ms=18.0, stim_source="abf_epochs_step",
    )
    res = analyze_paced_recording(rec, AnalysisConfig(sweeps=5, sweeps_sd=8))
    assert res.bvr.n_pairs == 0
    assert np.isnan(res.summary["SD1 (ms)"])
    assert res.qc_status == "review"
    assert any("without an AP" in w for w in res.qc_warnings)


def test_steady_state_rejects_depolarized_window():
    """Steady-state selector must verify ALL beats in a window are polarized, not just the first."""
    t = np.arange(0.0, 300.0, 0.5)
    cfg = AnalysisConfig(sweeps=5, sweeps_sd=10, apd_values=(30, 90))

    beats = []
    for i in range(1, 21):
        if i <= 10:
            ed = -82.0
            apd = 180.0 + (0.2 if i % 2 == 0 else -0.2)
        else:
            ed = -55.0
            apd = 100.0
        v = _make_synthetic_ap(t, ediast=ed, peak=40.0, apd50=apd * 0.5, apd90=apd)
        beats.append(measure_single_ap(i, t, v, ed, int(np.argmax(v)), cfg))

    ss = select_steady_state(beats, window_size=5, ediast_quantile=0.55, config=cfg)
    assert len(ss) == 5
    assert all(s <= 10 for s in ss)
    assert ss == list(range(ss[0], ss[0] + 5))


def test_ead_detection_vs_physiological_phase1_notch():
    """True late Phase 2/3 EAD must be flagged; physiological early Phase 1 notch must NOT."""
    t = np.arange(0.0, 400.0, 0.2)
    v_notch = _make_synthetic_ap(t, apd50=130.0, apd90=210.0, phase1_notch_mv=12.0)
    v_ead = _make_synthetic_ap(t, apd50=130.0, apd90=210.0, ead_amp_mv=14.0)

    has_ead_n, _ = detect_ead(t, v_notch, int(np.argmax(v_notch)), len(t), -80.0, float(np.max(v_notch)), 5.0)
    has_ead_e, reb_e = detect_ead(t, v_ead, int(np.argmax(v_ead)), len(t), -80.0, float(np.max(v_ead)), 5.0)

    assert not has_ead_n
    assert has_ead_e
    assert reb_e >= 5.0


def test_spontaneous_detection_rr_spurious_rejection_and_save_modes():
    """Spontaneous gap-free analysis detects true beats, ignores ripples, aligns RR, honors SS vs All."""
    si_ms = 0.5
    cycle_ms = 250.0  # 4.0 Hz
    n_beats = 12
    t = np.arange(0.0, n_beats * cycle_ms + 100.0, si_ms)
    v = np.full_like(t, -60.0)

    for b in range(n_beats):
        t0 = 40.0 + b * cycle_ms
        local_t = t - t0
        mask = (local_t >= 0.0) & (local_t < cycle_ms - 10.0)
        v[mask] = _make_synthetic_ap(
            local_t[mask], ediast=-60.0, peak=20.0, t_up_start=10.0, t_peak=14.0, apd50=45.0, apd90=80.0
        )

    v += 8.0 * np.exp(-0.5 * ((t - (40.0 + 2.5 * cycle_ms)) / 5.0) ** 2)
    rec = SpontaneousRecording(filepath=Path("synth_san.abf"), condition="SAN_CTR", time_ms=t, voltage_mv=v, si_ms=si_ms)

    cfg_ss = AnalysisConfig(
        recording_mode=RecordingMode.SPONTANEOUS, save_mode=SaveMode.SS,
        apd_values=(30, 50, 90), sweeps=5, sweeps_sd=8,
        min_peak_height_mv=-10.0, min_prominence_mv=20.0, min_peak_distance_ms=100.0,
    )
    res_ss = analyze_spontaneous_recording(rec, cfg_ss)
    assert res_ss.n_total_beats == n_beats - 2
    assert len(res_ss.ss_sweeps) == 5
    assert res_ss.summary["MDP (mV)"] == pytest.approx(-60.0, abs=0.5)
    assert res_ss.summary["RR (ms)"] == pytest.approx(250.0, abs=1.0)
    assert res_ss.summary["Frequency (Hz)"] == pytest.approx(4.0, abs=0.05)
    assert res_ss.summary["APD 90 (ms)"] == pytest.approx(80.0, abs=0.5)

    cfg_all = AnalysisConfig(
        recording_mode=RecordingMode.SPONTANEOUS, save_mode=SaveMode.ALL,
        apd_values=(30, 50, 90), sweeps=5, sweeps_sd=8,
        min_peak_height_mv=-10.0, min_prominence_mv=20.0, min_peak_distance_ms=100.0,
    )
    res_all = analyze_spontaneous_recording(rec, cfg_all)
    assert len(res_all.ss_sweeps) == n_beats - 2


def test_insufficient_sweeps_and_flat_spontaneous_raise_clean_errors():
    """Short paced recordings and flat spontaneous traces raise informative ValueErrors."""
    t = np.arange(0.0, 200.0, 0.5)
    v = _make_synthetic_ap(t)
    short_rec = PacedRecording(
        filepath=Path("short.abf"), condition="c", time_ms=t,
        sweeps_mv=np.column_stack([v] * 3), si_ms=0.5,
        stim_start_ms=15.0, stim_end_ms=17.0, stim_source="none",
    )
    with pytest.raises(ValueError, match="only 3 sweeps"):
        analyze_paced_recording(short_rec, AnalysisConfig(sweeps=5))

    flat_rec = SpontaneousRecording(
        filepath=Path("flat.abf"), condition="c", time_ms=t,
        voltage_mv=np.full_like(t, -70.0), si_ms=0.5,
    )
    with pytest.raises(ValueError, match="at least 3 spontaneous APs"):
        analyze_spontaneous_recording(flat_rec, AnalysisConfig(recording_mode=RecordingMode.SPONTANEOUS))
