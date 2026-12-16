"""Unit tests for the BAPTA v2.0 core electrophysiological analysis engine."""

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
from bapta.config import AnalysisConfig, RecordingMode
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

    # Optional large biphasic stimulus artifact well before AP upstroke (15..17 ms)
    if stim_pulse:
        mask_stim = (t_ms >= 15.0) & (t_ms < 17.0)
        v[mask_stim] = ediast + 150.0  # creates huge +dV/dt at 15 ms and huge -dV/dt at 17 ms!

    # Linear upstroke from t_up_start to t_peak -> exact dV/dt_max = apa / (t_peak - t_up_start)
    up = (t_ms >= t_up_start) & (t_ms <= t_peak)
    v[up] = ediast + apa * (t_ms[up] - t_up_start) / (t_peak - t_up_start)

    # Phase 2 linear-ish plateau from peak to t_peak + apd50
    t50 = t_peak + apd50
    t90 = t_peak + apd90
    t_end = t90 + (t90 - t50) * 0.25  # smooth return to ediast

    p2 = (t_ms > t_peak) & (t_ms <= t50)
    v[p2] = peak - (peak - v50) * (t_ms[p2] - t_peak) / (t50 - t_peak)

    # Optional physiological early Phase 1 spike-and-dome notch (~6 ms after peak)
    if phase1_notch_mv > 0:
        notch = -phase1_notch_mv * np.exp(-0.5 * ((t_ms - (t_peak + 5.0)) / 1.5) ** 2)
        v[p2] += notch[p2]

    # Phase 3 repolarization from t50 to t90 -> exact -dV/dt_max = (v90 - v50) / (t90 - t50)
    p3 = (t_ms > t50) & (t_ms <= t90)
    v[p3] = v50 - (v50 - v90) * (t_ms[p3] - t50) / (t90 - t50)

    # Return from v90 to ediast
    p4 = (t_ms > t90) & (t_ms <= t_end)
    v[p4] = v90 - (v90 - ediast) * (t_ms[p4] - t90) / (t_end - t90)

    # Optional late Phase 2/3 EAD hump after 40% repolarization
    if ead_amp_mv > 0:
        t_ead = t_peak + 0.72 * apd90
        ead = ead_amp_mv * np.exp(-0.5 * ((t_ms - t_ead) / 4.0) ** 2)
        v += ead

    return v


def test_exact_parameters_and_artifact_immunity():
    """Verify exact APD interpolation, TTP, Triangulation, and immunity to pacing artifacts."""
    si_ms = 0.2  # 5 kHz
    t = np.arange(0.0, 500.0, si_ms)
    # Huge +150 mV square stimulus pulse at 15..17 ms (falling edge -750 V/s!)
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
    # Expected upstroke slope = 120 mV / 2 ms = 60 V/s (must NOT pick up stimulus edge!)
    assert s["dV/dt max (V/s)"] == pytest.approx(60.0, abs=1.0)
    # Expected repolarization slope = -48 mV / 80 ms = -0.6 V/s (must NOT pick up -750 V/s stim edge!)
    assert s["Negative dV/dt max (V/s)"] == pytest.approx(-0.6, abs=0.05)
    # TTP from 10% upstroke crossing to peak = 0.9 * 2.0 ms = 1.8 ms
    assert s["TTP (ms)"] == pytest.approx(1.8, abs=0.05)
    assert s["APD 50 (ms)"] == pytest.approx(120.0, abs=0.05)
    assert s["APD 90 (ms)"] == pytest.approx(200.0, abs=0.05)
    # APD30 on linear plateau 0..120 ms (50% drop) -> 30/50 * 120 = 72 ms -> Triangulation = 128 ms
    assert s["APD 30 (ms)"] == pytest.approx(72.0, abs=0.1)
    assert s["Triangulation (ms)"] == pytest.approx(128.0, abs=0.1)


def test_sd1_and_sd2_exact_heijman_formula():
    """Verify SD1 and SD2 match Heijman et al. (2013) with a SINGLE (K * sqrt(2)) division."""
    # Construct 31 beats (K = 30 pairs) with a clean linear drift: 100, 102, 104, ..., 160 ms
    apds = np.arange(100.0, 162.0, 2.0)  # length 31, mean = 130.0
    assert len(apds) == 31

    t = np.arange(0.0, 300.0, 0.5)
    cfg = AnalysisConfig(apd_values=(30, 90))
    beats = []
    for i, apd90 in enumerate(apds, start=1):
        v = _make_synthetic_ap(t, apd50=apd90 * 0.5, apd90=apd90)
        pk = int(np.argmax(v))
        beats.append(measure_single_ap(i, t, v, -80.0, pk, cfg))

    bvr = compute_bvr(beats, [b.sweep for b in beats])
    k = 30
    expected_sd1 = np.sum(np.abs(apds[1:] - apds[:-1])) / (k * math.sqrt(2.0))
    expected_sd2 = np.sum(np.abs(apds[:-1] + apds[1:] - 2.0 * np.mean(apds))) / (k * math.sqrt(2.0))

    assert bvr.n_pairs == 30
    assert bvr.sd1_ms == pytest.approx(expected_sd1, rel=1e-2)
    # Crucially, old v1.0 bug divided SD2 twice (~42.4x too small); verify exact value (~21.2 ms, NOT ~0.5 ms!)
    assert bvr.sd2_ms == pytest.approx(expected_sd2, rel=1e-2)
    assert bvr.sd2_ms > 15.0
    assert bvr.sd1_sd2_ratio == pytest.approx(expected_sd1 / expected_sd2, rel=1e-2)


def test_steady_state_rejects_depolarized_window():
    """Steady-state selector must verify ALL beats in a window are polarized, not just the first."""
    t = np.arange(0.0, 300.0, 0.5)
    cfg = AnalysisConfig(sweeps=5, sweeps_sd=10, apd_values=(30, 90))

    beats = []
    # Sweeps 1..10: steady polarized (-82 mV), APD90 ~ 180 ms (+/- 1 ms)
    # Sweeps 11..20: depolarized artifact (-55 mV) with artificially flat APD90 = 100.0 ms
    for i in range(1, 21):
        if i <= 10:
            ed = -82.0
            apd = 180.0 + (0.2 if i % 2 == 0 else -0.2)
        else:
            ed = -55.0
            apd = 100.0  # zero diff, would fool a naive APD-only selector!
        v = _make_synthetic_ap(t, ediast=ed, peak=40.0, apd50=apd * 0.5, apd90=apd)
        pk = int(np.argmax(v))
        beats.append(measure_single_ap(i, t, v, ed, pk, cfg))

    ss = select_steady_state(beats, window_size=5, ediast_quantile=0.55, config=cfg)
    assert len(ss) == 5
    # All selected sweeps must come from the polarized region (1..10)
    assert all(s <= 10 for s in ss)
    # Must be contiguous
    assert ss == list(range(ss[0], ss[0] + 5))


def test_ead_detection_vs_physiological_phase1_notch():
    """True late Phase 2/3 EAD must be flagged; physiological early Phase 1 notch must NOT."""
    t = np.arange(0.0, 400.0, 0.2)
    v_notch = _make_synthetic_ap(t, apd50=130.0, apd90=210.0, phase1_notch_mv=12.0)
    v_ead = _make_synthetic_ap(t, apd50=130.0, apd90=210.0, ead_amp_mv=14.0)

    pk_n = int(np.argmax(v_notch))
    pk_e = int(np.argmax(v_ead))

    has_ead_n, _ = detect_ead(t, v_notch, pk_n, len(t), -80.0, float(v_notch[pk_n]), rebound_threshold_mv=5.0)
    has_ead_e, reb_e = detect_ead(t, v_ead, pk_e, len(t), -80.0, float(v_ead[pk_e]), rebound_threshold_mv=5.0)

    assert not has_ead_n
    assert has_ead_e
    assert reb_e >= 5.0


def test_spontaneous_detection_rr_and_spurious_rejection():
    """Spontaneous gap-free analysis detects true beats, ignores noise ripples, and aligns RR."""
    si_ms = 0.5  # 2 kHz
    cycle_ms = 250.0  # exact 4.0 Hz
    n_beats = 12
    total_ms = n_beats * cycle_ms + 100.0
    t = np.arange(0.0, total_ms, si_ms)
    v = np.full_like(t, -60.0)

    for b in range(n_beats):
        t0 = 40.0 + b * cycle_ms
        # Build single beat relative to t0
        local_t = t - t0
        mask = (local_t >= 0.0) & (local_t < cycle_ms - 10.0)
        beat_v = _make_synthetic_ap(
            local_t[mask], ediast=-60.0, peak=20.0, t_up_start=10.0, t_peak=14.0, apd50=45.0, apd90=80.0
        )
        v[mask] = beat_v

    # Inject a small 8 mV spurious noise bump halfway between beat 3 and 4
    bump = 8.0 * np.exp(-0.5 * ((t - (40.0 + 2.5 * cycle_ms)) / 5.0) ** 2)
    v += bump

    rec = SpontaneousRecording(
        filepath=Path("synth_san.abf"),
        condition="SAN_CTR",
        time_ms=t,
        voltage_mv=v,
        si_ms=si_ms,
    )
    cfg = AnalysisConfig(
        recording_mode=RecordingMode.SPONTANEOUS,
        apd_values=(30, 50, 90),
        sweeps=5,
        sweeps_sd=8,
        min_peak_height_mv=-10.0,
        min_prominence_mv=20.0,
        min_peak_distance_ms=100.0,
    )
    res = analyze_spontaneous_recording(rec, cfg)
    s = res.summary

    assert res.n_total_beats == n_beats - 2  # excludes first & last edge beats cleanly
    assert s["MDP (mV)"] == pytest.approx(-60.0, abs=0.5)
    assert s["Peak (mV)"] == pytest.approx(20.0, abs=0.5)
    assert s["RR (ms)"] == pytest.approx(250.0, abs=1.0)
    assert s["Frequency (Hz)"] == pytest.approx(4.0, abs=0.05)
    assert s["APD 90 (ms)"] == pytest.approx(80.0, abs=0.5)
