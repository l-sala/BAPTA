"""Core cardiac action potential analysis engine for BAPTA v2.0.

Reuses and simplifies proven detection/interpolation logic from the lab's ECC AP analyzer
(prominence peak detection, spurious-peak filtering, smoothed diastolic valleys, sub-sample
linear interpolation for APDs and TTP, and Triangulation = APD90 - APD30) tailored for
absolute membrane potential (mV) patch-clamp recordings.

Key numerical fixes over BAPTA v1.0 (R):
  1. SD2 (Heijman et al. 2013) divides by (K * sqrt(2)) once, not twice (~42.4x fix).
  2. -dV/dt_max searches strictly post-peak (never picks up the falling stimulus artifact).
  3. APD and TTP crossings use exact sub-sample linear interpolation (first downward/upward crossing).
  4. Steady-state sweep selection enforces polarization/quality across ALL contiguous beats in the
     candidate window (not only the first beat) and actually applies the artifact guard.
  5. Gap-free spontaneous peak detection uses mV prominence + ECC spurious-peak rejection instead
     of exact integer-voltage matching, and aligns RR intervals 1-to-1 with each beat.
  6. Adds EAD / incomplete-repolarization / depolarization / dV/dt artifact QC flags per beat.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Any

import numpy as np
import pandas as pd
from scipy.signal import find_peaks, savgol_filter

from .config import AnalysisConfig, RecordingMode
from .io import PacedRecording, SpontaneousRecording


@dataclass
class BeatResult:
    """Extracted parameters and QC flags for one individual action potential."""

    sweep: int
    ediast_mv: float
    peak_time_ms: float
    peak_mv: float
    apa_mv: float
    dvdt_max_time_ms: float
    dvdt_max_vs: float
    neg_dvdt_max_time_ms: float
    neg_dvdt_max_vs: float
    ttp_ms: float
    triangulation_ms: float
    apds_ms: dict[int, float]           # {pct: duration_ms}
    apds_mv: dict[int, float]           # {pct: target_mv}
    apds_abs_time_ms: dict[int, float]  # {pct: absolute time in recording/sweep (ms)}
    rr_ms: float = float("nan")         # spontaneous only
    freq_hz: float = float("nan")       # spontaneous only
    has_ead: bool = False
    ead_rebound_mv: float = 0.0
    incomplete_repol: bool = False
    qc_flags: list[str] = field(default_factory=list)


@dataclass
class BVRResult:
    """Poincare beat-to-beat variability of APD90 (Heijman et al. 2013)."""

    sd1_ms: float
    sd2_ms: float
    sd1_sd2_ratio: float
    n_pairs: int
    sweeps: list[int]
    apd90_n: np.ndarray
    apd90_n1: np.ndarray


@dataclass
class RecordingAnalysis:
    """Complete analysis result for one patch-clamp recording file."""

    condition: str
    filename: str
    filepath: str
    mode: RecordingMode
    sampling_rate_hz: float
    si_ms: float
    n_total_beats: int
    beats: list[BeatResult]
    ss_sweeps: list[int]
    bvr_sweeps: list[int]
    bvr: BVRResult
    summary: dict[str, Any]
    qc_status: str                      # "good", "review", "failed"
    qc_warnings: list[str] = field(default_factory=list)
    # Extra data kept in memory for plotting & representative trace export
    stim_start_ms: float | None = None
    stim_end_ms: float | None = None
    stim_source: str = "none"
    # Paced trace cache (time_ms, sweeps_mv) or Spontaneous cache (time_ms, voltage_mv, peaks_idx, valleys_idx, segments)
    trace_cache: dict[str, Any] = field(default_factory=dict)


# ---------------------------------------------------------------------------
# Signal helpers
# ---------------------------------------------------------------------------

def compute_first_derivative(
    time_ms: np.ndarray,
    voltage_mv: np.ndarray,
    filter_mode: str = "none",
) -> tuple[np.ndarray, np.ndarray]:
    """Compute dV/dt in V/s (numerically equal to mV/ms).

    Returns (time_deriv_ms, dvdt_vs).
    """
    n = len(voltage_mv)
    if n < 2:
        return np.array([], dtype=float), np.array([], dtype=float)

    if filter_mode == "savgol" and n >= 7:
        si_ms = float(np.median(np.diff(time_ms)))
        # ~0.6 ms window, odd, at least 5 samples and at most 15; polyorder=2 avoids cubic ringing at sharp AP peaks
        win = max(5, min(15, int(round(0.6 / max(si_ms, 1e-6))) | 1))
        if win >= n:
            win = (n - 1) | 1
        if win >= 5:
            dvdt = savgol_filter(voltage_mv, window_length=win, polyorder=2, deriv=1, delta=si_ms)
            return time_ms.copy(), dvdt

    dt = np.diff(time_ms)
    dt = np.where(dt == 0, 1e-12, dt)
    dvdt = np.diff(voltage_mv) / dt
    return time_ms[1:].copy(), dvdt


def _interp_crossing_time(
    t: np.ndarray,
    v: np.ndarray,
    idx: int,
    target_v: float,
) -> float:
    """Linear sub-sample interpolation of crossing time between idx-1 and idx."""
    if idx <= 0:
        return float(t[0])
    v1, v2 = float(v[idx - 1]), float(v[idx])
    t1, t2 = float(t[idx - 1]), float(t[idx])
    if v2 == v1:
        return t2
    frac = (target_v - v1) / (v2 - v1)
    frac = max(0.0, min(1.0, frac))
    return t1 + frac * (t2 - t1)


def compute_ediast_paced(
    time_ms: np.ndarray,
    voltage_mv: np.ndarray,
    stim_start_ms: float | None,
) -> float:
    """Resting membrane potential (Ediast) from the quiet pre-stimulus baseline."""
    if stim_start_ms is not None and stim_start_ms > time_ms[0]:
        pre_idx = int(np.searchsorted(time_ms, stim_start_ms)) - 2
        if pre_idx >= 5:
            si_ms = float(np.median(np.diff(time_ms[: min(len(time_ms), 20)])))
            win_pts = max(10, int(round(10.0 / max(si_ms, 1e-6))))
            start = max(0, pre_idx - win_pts)
            return float(np.mean(voltage_mv[start:pre_idx]))
    n_pts = min(10, len(voltage_mv))
    return float(np.mean(voltage_mv[:n_pts]))


def find_peak_paced(
    time_ms: np.ndarray,
    voltage_mv: np.ndarray,
    stim_end_ms: float | None,
    peak_search_frac: float = 0.25,
    stim_start_ms: float | None = None,
) -> tuple[int, float, float]:
    """Find AP upstroke peak strictly after brief stimulus pulses.

    For long current-injection protocols (> 5 ms pulse, e.g. human atrial CMs) where
    the AP fires and peaks BEFORE the pulse ends, if the post-stimulus maximum lands
    immediately at stim_end_ms (trace already falling), search back inside the pulse
    after the initial 2 ms capacitive onset to capture the true overshoot peak.
    """
    n = len(voltage_mv)
    start_idx = 0
    if stim_end_ms is not None and stim_end_ms > time_ms[0]:
        start_idx = int(np.searchsorted(time_ms, stim_end_ms, side="left"))
        start_idx = min(start_idx, max(0, n - 2))

    # Search at least 150 ms after stimulus (covers slow-upstroke hiPSC-CMs) or peak_search_frac of sweep
    t_start = float(time_ms[start_idx])
    t_window_end = max(t_start + 150.0, float(time_ms[0]) + (time_ms[-1] - time_ms[0]) * peak_search_frac)
    t_window_end = min(t_window_end, float(time_ms[0]) + (time_ms[-1] - time_ms[0]) * 0.55)
    end_idx = int(np.searchsorted(time_ms, t_window_end, side="right"))
    end_idx = max(start_idx + 2, min(n, end_idx))

    local_idx = int(np.argmax(voltage_mv[start_idx:end_idx]))
    peak_idx = start_idx + local_idx

    # Long-pulse fallback: AP peaked inside the stimulus step (already falling at stim_end_ms)
    if (
        stim_start_ms is not None
        and stim_end_ms is not None
        and (stim_end_ms - stim_start_ms) > 5.0
        and (float(time_ms[peak_idx]) - stim_end_ms) <= 1.0
    ):
        alt_start = int(np.searchsorted(time_ms, stim_start_ms + 2.0, side="left"))
        alt_start = max(0, min(alt_start, end_idx - 2))
        alt_idx = alt_start + int(np.argmax(voltage_mv[alt_start:end_idx]))
        if voltage_mv[alt_idx] >= voltage_mv[peak_idx]:
            peak_idx = alt_idx

    return peak_idx, float(time_ms[peak_idx]), float(voltage_mv[peak_idx])


def find_dvdt_max_paced(
    time_deriv: np.ndarray,
    dvdt: np.ndarray,
    stim_end_ms: float | None,
    peak_time_ms: float,
    artifact_dip_vs: float = -1.0,
    stim_start_ms: float | None = None,
) -> tuple[float, float]:
    """Find maximum upstroke velocity dV/dt_max between stimulus end and AP peak.

    Handles long current-injection pulses (> 5 ms) where the AP upstroke occurs during
    the pulse (peak_time_ms <= stim_end_ms + 1 ms) by searching from stim_start_ms + 2 ms.
    """
    if len(dvdt) == 0:
        return float("nan"), float("nan")

    def _search_range(t_lo: float | None, t_hi: float, apply_dip_guard: bool) -> tuple[float, float]:
        s_idx = 0
        if t_lo is not None and t_lo > time_deriv[0]:
            s_idx = int(np.searchsorted(time_deriv, t_lo, side="left"))
        e_idx = int(np.searchsorted(time_deriv, t_hi, side="right"))
        e_idx = max(s_idx + 1, min(len(dvdt), e_idx))
        s_idx = min(s_idx, e_idx - 1)

        reg_t = time_deriv[s_idx:e_idx]
        reg_dv = dvdt[s_idx:e_idx]

        if apply_dip_guard:
            neg_dips = np.where(reg_dv < artifact_dip_vs)[0]
            if len(neg_dips) > 0:
                first_dip = int(neg_dips[0])
                if first_dip + 1 < len(reg_dv) and np.max(reg_dv[first_dip + 1 :]) > 5.0:
                    reg_t = reg_t[first_dip + 1 :]
                    reg_dv = reg_dv[first_dip + 1 :]

        if len(reg_dv) == 0:
            return float("nan"), float("nan")
        best = int(np.argmax(reg_dv))
        return float(reg_t[best]), float(reg_dv[best])

    # Long-pulse case: AP peaked before or right at stim_end_ms
    if (
        stim_start_ms is not None
        and stim_end_ms is not None
        and (stim_end_ms - stim_start_ms) > 5.0
        and peak_time_ms <= stim_end_ms + 1.0
    ):
        return _search_range(stim_start_ms + 2.0, peak_time_ms, apply_dip_guard=False)

    t_best, dv_best = _search_range(stim_end_ms, peak_time_ms, apply_dip_guard=True)
    if (
        (not np.isfinite(dv_best) or dv_best < 2.0)
        and stim_start_ms is not None
        and stim_end_ms is not None
        and (stim_end_ms - stim_start_ms) > 5.0
    ):
        t_alt, dv_alt = _search_range(stim_start_ms + 2.0, peak_time_ms, apply_dip_guard=False)
        if np.isfinite(dv_alt) and dv_alt > dv_best:
            return t_alt, dv_alt
    return t_best, dv_best


def find_neg_dvdt_max(
    time_ms: np.ndarray,
    voltage_mv: np.ndarray,
    time_deriv: np.ndarray,
    dvdt: np.ndarray,
    peak_time_ms: float,
    repol_end_ms: float | None = None,
    filter_mode: str = "none",
) -> tuple[float, float]:
    """Find maximum repolarization velocity (-dV/dt_max) strictly during AP repolarization.

    Restricts the search to [peak_time_ms .. repol_end_ms] so late-diastolic artifacts
    cannot corrupt -dV/dt_max. For ultra-high sampling rates (> 12.5 kHz, si < 0.08 ms),
    uses a ~1 ms Savitzky-Golay derivative to prevent ADC quantization noise from
    dominating slow Phase 3 repolarization.
    """
    if len(dvdt) == 0 or len(time_ms) < 3:
        return float("nan"), float("nan")

    si_ms = float(np.median(np.diff(time_ms[: min(len(time_ms), 25)])))
    # High sampling rate (> 12.5 kHz): smooth repolarization derivative over ~1 ms
    if filter_mode == "none" and si_ms > 0 and si_ms < 0.08:
        p_idx = int(np.searchsorted(time_ms, peak_time_ms, side="left"))
        e_idx = int(np.searchsorted(time_ms, repol_end_ms, side="right")) if repol_end_ms is not None else len(time_ms)
        e_idx = min(len(time_ms), max(p_idx + 7, e_idx))
        seg_t = time_ms[p_idx:e_idx]
        seg_v = voltage_mv[p_idx:e_idx]
        win = max(5, int(round(1.0 / si_ms)) | 1)
        if win < len(seg_v):
            dv_sm = savgol_filter(seg_v, window_length=win, polyorder=3, deriv=1, delta=si_ms)
            # Exclude edge half-window right at the peak and end
            pad = min(win // 2, len(dv_sm) // 4)
            sub_t = seg_t[pad : len(dv_sm) - pad] if pad > 0 and len(dv_sm) > 2 * pad + 2 else seg_t
            sub_dv = dv_sm[pad : len(dv_sm) - pad] if pad > 0 and len(dv_sm) > 2 * pad + 2 else dv_sm
            if len(sub_dv) > 0:
                best = int(np.argmin(sub_dv))
                return float(sub_t[best]), float(sub_dv[best])

    # When Savitzky-Golay derivative was applied globally, skip half the kernel width after peak
    # so the filter window never straddles the sharp Phase 0 upstroke apex.
    t_search_start = peak_time_ms
    if filter_mode == "savgol" and si_ms > 0:
        win = max(5, min(15, int(round(0.6 / max(si_ms, 1e-6))) | 1))
        t_search_start = peak_time_ms + (win // 2 + 1) * si_ms

    start_idx = int(np.searchsorted(time_deriv, t_search_start, side="right"))
    if start_idx >= len(dvdt):
        return float("nan"), float("nan")
    end_idx = int(np.searchsorted(time_deriv, repol_end_ms, side="right")) if repol_end_ms is not None else len(dvdt)
    end_idx = max(start_idx + 1, min(len(dvdt), end_idx))
    reg_t = time_deriv[start_idx:end_idx]
    reg_dv = dvdt[start_idx:end_idx]
    best = int(np.argmin(reg_dv))
    return float(reg_t[best]), float(reg_dv[best])


def detect_ead(
    time_ms: np.ndarray,
    voltage_mv: np.ndarray,
    peak_idx: int,
    end_idx: int,
    baseline_mv: float,
    peak_mv: float,
    rebound_threshold_mv: float = 5.0,
) -> tuple[bool, float]:
    """Detect Phase 2/3 early afterdepolarizations (EADs) without false-flagging Phase 1 notches.

    Requires:
      - At least 20 ms after the peak (excludes physiological Phase 1 spike-and-dome notch).
      - Signal has already repolarized by >= 25% of APA (below peak - 0.25 * APA) and stays
        above 85% repolarization.
      - Smoothed (~5 ms boxcar) voltage rebounds upward by >= rebound_threshold_mv after
        reaching a local running minimum during Phase 2/3.
    """
    apa = peak_mv - baseline_mv
    if apa <= 10.0 or end_idx - peak_idx < 10:
        return False, 0.0

    t_seg = time_ms[peak_idx:end_idx]
    v_seg = voltage_mv[peak_idx:end_idx]
    if len(t_seg) < 10:
        return False, 0.0

    si_ms = float(np.median(np.diff(t_seg[: min(len(t_seg), 20)])))
    k = max(3, int(round(5.0 / max(si_ms, 1e-6))))
    if k < len(v_seg):
        kernel = np.ones(k, dtype=float) / k
        v_smooth = np.convolve(v_seg, kernel, mode="same")
        # Keep edges unattenuated
        pad = k // 2
        v_smooth[:pad] = v_seg[:pad]
        v_smooth[-pad:] = v_seg[-pad:]
    else:
        v_smooth = v_seg

    t_rel = t_seg - t_seg[0]
    upper_v = peak_mv - 0.25 * apa
    lower_v = baseline_mv + 0.12 * apa  # stop before noisy resting baseline

    # Stop searching once repolarization completes below lower_v
    repol_hits = np.where((t_rel >= 15.0) & (v_smooth <= lower_v))[0]
    stop_i = int(repol_hits[0]) if len(repol_hits) > 0 else len(v_smooth)

    # Start searching once t_rel >= 20 ms AND voltage has passed 25% repolarization
    start_hits = np.where((t_rel[:stop_i] >= 20.0) & (v_smooth[:stop_i] <= upper_v))[0]
    if len(start_hits) == 0:
        return False, 0.0
    start_i = int(start_hits[0])
    if stop_i - start_i < 5:
        return False, 0.0

    sub = v_smooth[start_i:stop_i]
    running_min = np.minimum.accumulate(sub)
    rebounds = sub - running_min
    max_rebound = float(np.max(rebounds)) if len(rebounds) > 0 else 0.0
    return max_rebound >= rebound_threshold_mv, max_rebound


def measure_single_ap(
    sweep_num: int,
    time_ms: np.ndarray,
    voltage_mv: np.ndarray,
    ediast_mv: float,
    peak_idx: int,
    config: AnalysisConfig,
    stim_end_ms: float | None = None,
    stim_start_ms: float | None = None,
    abs_time_offset_ms: float = 0.0,
    is_paced: bool = True,
    rr_ms: float = float("nan"),
) -> BeatResult:
    """Extract all BAPTA + ECC-aligned parameters and QC flags for one AP beat."""
    peak_time_ms = float(time_ms[peak_idx])
    peak_mv = float(voltage_mv[peak_idx])
    apa_mv = peak_mv - ediast_mv

    # Derivative (V/s)
    t_deriv, dvdt = compute_first_derivative(time_ms, voltage_mv, filter_mode=config.dvdt_filter)
    if is_paced:
        dvdt_x, dvdt_y = find_dvdt_max_paced(
            t_deriv,
            dvdt,
            stim_end_ms,
            peak_time_ms,
            artifact_dip_vs=config.dvdt_artifact_dip_vs,
            stim_start_ms=stim_start_ms,
        )
    else:
        pre_mask = t_deriv <= peak_time_ms
        if np.any(pre_mask):
            pre_t = t_deriv[pre_mask]
            pre_dv = dvdt[pre_mask]
            idx_max = int(np.argmax(pre_dv))
            dvdt_x, dvdt_y = float(pre_t[idx_max]), float(pre_dv[idx_max])
        else:
            dvdt_x, dvdt_y = float("nan"), float("nan")

    # Time to Peak (TTP): from 10% upstroke crossing to peak (ECC Voltage_TTP_90 convention)
    ttp_ms = float("nan")
    if apa_mv > 1.0 and peak_idx > 0:
        up_start = 0
        if is_paced and stim_start_ms is not None and stim_end_ms is not None and (stim_end_ms - stim_start_ms) > 5.0 and peak_time_ms <= stim_end_ms + 1.0:
            up_start = min(peak_idx, int(np.searchsorted(time_ms, stim_start_ms, side="left")))
        elif is_paced and stim_end_ms is not None and stim_end_ms > time_ms[0]:
            up_start = min(peak_idx, int(np.searchsorted(time_ms, stim_end_ms, side="left")))
        pre_t = time_ms[up_start : peak_idx + 1]
        pre_v = voltage_mv[up_start : peak_idx + 1]
        target_10 = ediast_mv + 0.10 * apa_mv
        below = np.where(pre_v <= target_10)[0]
        if len(below) > 0:
            last_below = int(below[-1])
            cross_idx = min(last_below + 1, len(pre_v) - 1)
            t_cross = _interp_crossing_time(pre_t, pre_v, cross_idx, target_10)
            ttp_ms = max(0.0, peak_time_ms - t_cross)
        else:
            ttp_ms = max(0.0, peak_time_ms - float(pre_t[0]))

    # Sub-sample interpolated APDs (first downward crossing post-peak, adapted from ECC AP_analysis.py)
    t_post = time_ms[peak_idx:]
    v_post = voltage_mv[peak_idx:]
    apds_ms: dict[int, float] = {}
    apds_mv: dict[int, float] = {}
    apds_abs_time_ms: dict[int, float] = {}
    incomplete_repol = False

    for pct in config.apd_values_with_triangulation:
        target_v = ediast_mv + apa_mv * ((100.0 - pct) / 100.0)
        apds_mv[pct] = float(target_v)
        if apa_mv <= 1.0 or len(v_post) < 2:
            apds_ms[pct] = float("nan")
            apds_abs_time_ms[pct] = float("nan")
            if pct == 90:
                incomplete_repol = True
            continue

        hits = np.where(v_post <= target_v)[0]
        if len(hits) > 0:
            fi = int(hits[0])
            t_cross = _interp_crossing_time(t_post, v_post, fi, target_v)
            apds_ms[pct] = max(0.0, t_cross - peak_time_ms)
            apds_abs_time_ms[pct] = t_cross + abs_time_offset_ms
        else:
            apds_ms[pct] = float("nan")
            apds_abs_time_ms[pct] = float("nan")
            if pct == 90:
                incomplete_repol = True

    apd90 = apds_ms.get(90, float("nan"))
    apd30 = apds_ms.get(30, float("nan"))
    triangulation_ms = float(apd90 - apd30) if (np.isfinite(apd90) and np.isfinite(apd30)) else float("nan")

    # Maximum repolarization velocity strictly inside the AP repolarization window
    repol_end_ms = (peak_time_ms + apd90 + 30.0) if np.isfinite(apd90) else None
    neg_dvdt_x, neg_dvdt_y = find_neg_dvdt_max(
        time_ms,
        voltage_mv,
        t_deriv,
        dvdt,
        peak_time_ms,
        repol_end_ms=repol_end_ms,
        filter_mode=config.dvdt_filter,
    )

    # EAD check during Phase 2-3
    has_ead, ead_rebound_mv = detect_ead(
        time_ms,
        voltage_mv,
        peak_idx=peak_idx,
        end_idx=len(voltage_mv),
        baseline_mv=ediast_mv,
        peak_mv=peak_mv,
        rebound_threshold_mv=config.qc_ead_rebound_mv,
    )

    # Beat-level QC flags
    qc_flags: list[str] = []
    if incomplete_repol:
        qc_flags.append("incomplete_repolarization")
    if ediast_mv > config.qc_ediast_max_mv:
        qc_flags.append("depolarized_baseline")
    elif ediast_mv < config.qc_ediast_min_mv:
        qc_flags.append("hyperpolarized_baseline")
    if apa_mv < config.qc_apa_min_mv:
        qc_flags.append("low_amplitude")
    if peak_mv < config.qc_peak_min_mv:
        qc_flags.append("low_peak")
    elif peak_mv > config.qc_peak_max_mv:
        qc_flags.append("high_peak_artifact")
    if np.isfinite(dvdt_y) and dvdt_y > config.qc_dvdt_max_cap_vs:
        qc_flags.append("high_dvdt_artifact")
    if has_ead:
        qc_flags.append("ead_suspected")

    freq_hz = 1000.0 / rr_ms if (np.isfinite(rr_ms) and rr_ms > 0) else float("nan")

    return BeatResult(
        sweep=sweep_num,
        ediast_mv=ediast_mv,
        peak_time_ms=peak_time_ms,
        peak_mv=peak_mv,
        apa_mv=apa_mv,
        dvdt_max_time_ms=dvdt_x,
        dvdt_max_vs=dvdt_y,
        neg_dvdt_max_time_ms=neg_dvdt_x,
        neg_dvdt_max_vs=neg_dvdt_y,
        ttp_ms=ttp_ms,
        triangulation_ms=triangulation_ms,
        apds_ms=apds_ms,
        apds_mv=apds_mv,
        apds_abs_time_ms=apds_abs_time_ms,
        rr_ms=rr_ms,
        freq_hz=freq_hz,
        has_ead=has_ead,
        ead_rebound_mv=ead_rebound_mv,
        incomplete_repol=incomplete_repol,
        qc_flags=qc_flags,
    )


# ---------------------------------------------------------------------------
# Spontaneous (gap-free) peak & valley detection (adapted from ECC AP_analysis.py)
# ---------------------------------------------------------------------------

def _filter_spurious_peaks(voltage_mv: np.ndarray, peaks: np.ndarray, min_dist_samples: int) -> np.ndarray:
    """ECC-derived quality filter removing low-amplitude ripples and premature double peaks."""
    if len(peaks) < 3:
        return peaks

    # 1. Per-peak amplitude vs local pre-peak trough; discard < 25% of median amplitude
    amps = np.empty(len(peaks), dtype=float)
    for i, p in enumerate(peaks):
        left = int(peaks[i - 1]) if i > 0 else max(0, int(p) - min_dist_samples)
        trough = float(np.min(voltage_mv[left:p])) if p > left else float(voltage_mv[p])
        amps[i] = float(voltage_mv[p]) - trough

    med_amp = float(np.median(amps))
    if med_amp > 0:
        peaks = peaks[amps >= 0.25 * med_amp]
    if len(peaks) < 3:
        return peaks

    # 2. Discard double peaks closer than 40% of the median inter-peak interval (keep taller)
    intervals = np.diff(peaks)
    med_int = float(np.median(intervals))
    close_thresh = 0.40 * med_int

    kept = [int(peaks[0])]
    for i in range(1, len(peaks)):
        p = int(peaks[i])
        if (p - kept[-1]) < close_thresh:
            if voltage_mv[p] > voltage_mv[kept[-1]]:
                kept[-1] = p
        else:
            kept.append(p)
    return np.asarray(kept, dtype=int)


def detect_spontaneous_peaks_and_valleys(
    time_ms: np.ndarray,
    voltage_mv: np.ndarray,
    si_ms: float,
    config: AnalysisConfig,
) -> tuple[np.ndarray, np.ndarray]:
    """Detect AP peaks and intervening smoothed diastolic valleys (MDPs) in a gap-free trace."""
    min_dist = max(1, int(round(config.min_peak_distance_ms / max(si_ms, 1e-6))))

    # Mild smoothing only for initial peak finding on very noisy high-rate traces (~1 ms)
    k_peak = max(1, int(round(1.0 / max(si_ms, 1e-6))))
    if k_peak >= 3 and k_peak < len(voltage_mv):
        v_find = np.convolve(voltage_mv, np.ones(k_peak) / k_peak, mode="same")
    else:
        v_find = voltage_mv

    raw_peaks, _ = find_peaks(
        v_find,
        height=config.min_peak_height_mv,
        prominence=config.min_prominence_mv,
        distance=min_dist,
    )

    if len(raw_peaks) == 0:
        return np.array([], dtype=int), np.array([], dtype=int)

    # Refine each peak to the exact raw voltage maximum within +/- 5 ms
    half_win = max(1, int(round(5.0 / max(si_ms, 1e-6))))
    refined = []
    for p in raw_peaks:
        lo = max(0, int(p) - half_win)
        hi = min(len(voltage_mv), int(p) + half_win + 1)
        exact_p = lo + int(np.argmax(voltage_mv[lo:hi]))
        if voltage_mv[exact_p] <= config.qc_peak_max_mv + 15.0:
            if not refined or exact_p != refined[-1]:
                refined.append(exact_p)

    peaks = np.asarray(refined, dtype=int)
    peaks = _filter_spurious_peaks(voltage_mv, peaks, min_dist)

    if len(peaks) < 3:
        return peaks, np.array([], dtype=int)

    # Smoothed diastolic valley search between consecutive peaks (adapted from ECC AP_analysis.py)
    valleys = []
    smooth_k = max(3, int(round(2.0 / max(si_ms, 1e-6))))
    for i in range(len(peaks) - 1):
        p1, p2 = int(peaks[i]), int(peaks[i + 1])
        seg = voltage_mv[p1:p2]
        if len(seg) == 0:
            valleys.append(p1)
            continue
        k = min(smooth_k, len(seg))
        if k >= 3:
            sm = np.convolve(seg, np.ones(k) / k, mode="same")
            pad = k // 2
            sm[:pad] = seg[:pad]
            sm[-pad:] = seg[-pad:]
        else:
            sm = seg
        # Take last minimum if flat (matches v1 diastolic end convention)
        min_v = float(np.min(sm))
        idxs = np.where(sm == min_v)[0]
        valleys.append(p1 + int(idxs[-1]))

    return peaks, np.asarray(valleys, dtype=int)


# ---------------------------------------------------------------------------
# Steady-state selection & Poincare BVR (SD1 / SD2)
# ---------------------------------------------------------------------------

def select_steady_state(
    beats: list[BeatResult],
    window_size: int,
    ediast_quantile: float = 0.55,
    config: AnalysisConfig | None = None,
) -> list[int]:
    """Select the most stable contiguous window of `window_size` beats.

    Fixes v1.0 bugs:
      1. Requires finite APD90 and rejects severe artifact beats (when clean windows exist).
      2. Checks that EVERY beat in the contiguous window satisfies the Ediast quantile
         (not only the first beat of the window).
      3. Relaxes Ediast quantile smoothly (+0.05 up to 1.0) until >= 1 valid contiguous window
         exists, then picks the window with minimal cumulative |diff(APD90)| (latest tie-break).
    """
    if not beats:
        return []
    n = len(beats)
    if n <= window_size:
        return [b.sweep for b in beats if np.isfinite(b.apds_ms.get(90, float("nan")))] or [b.sweep for b in beats]

    apd90 = np.array([b.apds_ms.get(90, float("nan")) for b in beats], dtype=float)
    ediast = np.array([b.ediast_mv for b in beats], dtype=float)
    apa = np.array([b.apa_mv for b in beats], dtype=float)
    peak = np.array([b.peak_mv for b in beats], dtype=float)

    finite_mask = np.isfinite(apd90) & np.isfinite(ediast)
    if config is not None:
        clean_mask = (
            finite_mask
            & (ediast >= config.qc_ediast_min_mv)
            & (ediast <= config.qc_ediast_max_mv)
            & (apa >= config.qc_apa_min_mv)
            & (peak >= config.qc_peak_min_mv)
            & (peak <= config.qc_peak_max_mv)
            & (~np.array([b.incomplete_repol for b in beats], dtype=bool))
        )
    else:
        clean_mask = finite_mask

    def _find_best_window(base_mask: np.ndarray) -> list[int] | None:
        valid_ediast = ediast[base_mask]
        if len(valid_ediast) < window_size:
            return None

        # If substantial baseline depolarization drift (> 5 mV) exists, search the most
        # polarized cluster first so a depolarized plateau can never outrank healthy beats.
        spread_mv = float(np.max(valid_ediast) - np.min(valid_ediast))
        if spread_mv > 5.0:
            q_start = min(float(ediast_quantile), max(0.25, window_size / len(valid_ediast)))
        else:
            q_start = float(ediast_quantile)

        q = q_start
        while q <= 1.0001:
            thresh = float(np.quantile(valid_ediast, min(q, 1.0)))
            eligible = base_mask & (ediast <= thresh + 1e-12)
            # Find all contiguous windows [start .. start + window_size - 1] where EVERY beat is eligible
            candidates: list[tuple[float, int]] = []
            for start in range(0, n - window_size + 1):
                if np.all(eligible[start : start + window_size]):
                    win_apd = apd90[start : start + window_size]
                    cost = float(np.sum(np.abs(np.diff(win_apd)))) if window_size > 1 else 0.0
                    candidates.append((cost, start))
            if candidates:
                min_cost = min(c[0] for c in candidates)
                # Tie-break toward the latest steady-state window (matches BAPTA v1)
                best_start = max(s for c, s in candidates if abs(c - min_cost) <= 1e-12)
                return [beats[i].sweep for i in range(best_start, best_start + window_size)]
            q += 0.05
        return None

    # First try strict clean physiological beats; if no full contiguous window exists, fall back to finite APD90
    selected = _find_best_window(clean_mask)
    if selected is None:
        selected = _find_best_window(finite_mask)
    if selected is None:
        # Last resort: take last `window_size` beats with finite APD90 (non-contiguous if unavoidable)
        finite_sweeps = [b.sweep for b in beats if np.isfinite(b.apds_ms.get(90, float("nan")))]
        return finite_sweeps[-window_size:] if finite_sweeps else [b.sweep for b in beats[:window_size]]
    return selected


def compute_bvr(beats: list[BeatResult], sweeps_selected: list[int]) -> BVRResult:
    """Compute Poincare SD1 (STV) and SD2 (LTV) of APD90 (Heijman et al. 2013).

    For M contiguous beats (K = M - 1 consecutive pairs):
        SD1 = sum(|APD_{n+1} - APD_n|) / (K * sqrt(2))
        SD2 = sum(|APD_n + APD_{n+1} - 2 * mean(APD)|) / (K * sqrt(2))

    Beat-to-beat variability is only defined between adjacent beats, so two beats separated by
    a missing one (a sweep without an AP, or without a finite APD90) do not form a pair.
    """
    by_sweep = {b.sweep: b for b in beats}
    ordered = [by_sweep[s] for s in sweeps_selected if s in by_sweep]
    valid = [(b.sweep, b.apds_ms.get(90, float("nan"))) for b in ordered if np.isfinite(b.apds_ms.get(90, float("nan")))]

    sweeps = np.array([s for s, _ in valid], dtype=int)
    adjacent = np.diff(sweeps) == 1

    if not adjacent.any():
        return BVRResult(
            sd1_ms=float("nan"),
            sd2_ms=float("nan"),
            sd1_sd2_ratio=float("nan"),
            n_pairs=0,
            sweeps=[s for s, _ in valid],
            apd90_n=np.array([], dtype=float),
            apd90_n1=np.array([], dtype=float),
        )

    vals = np.array([v for _, v in valid], dtype=float)
    apd_n = vals[:-1][adjacent]
    apd_n1 = vals[1:][adjacent]
    k = len(apd_n)
    denom = k * math.sqrt(2.0)

    mean_apd = float(np.mean(vals))
    sd1 = float(np.sum(np.abs(apd_n1 - apd_n)) / denom)
    sd2 = float(np.sum(np.abs(apd_n + apd_n1 - 2.0 * mean_apd)) / denom)
    ratio = float(sd1 / sd2) if sd2 > 0 else float("nan")

    return BVRResult(
        sd1_ms=sd1,
        sd2_ms=sd2,
        sd1_sd2_ratio=ratio,
        n_pairs=k,
        sweeps=[s for s, _ in valid],
        apd90_n=apd_n,
        apd90_n1=apd_n1,
    )


# ---------------------------------------------------------------------------
# Summary aggregation & QC assessment
# ---------------------------------------------------------------------------

def _safe_mean(values: list[float]) -> float:
    arr = np.asarray(values, dtype=float)
    arr = arr[np.isfinite(arr)]
    return float(np.mean(arr)) if len(arr) > 0 else float("nan")


def _summarize_recording(
    condition: str,
    filename: str,
    mode: RecordingMode,
    beats: list[BeatResult],
    selected_sweeps: list[int],
    bvr: BVRResult,
    config: AnalysisConfig,
) -> tuple[dict[str, Any], str, list[str]]:
    by_sweep = {b.sweep: b for b in beats}
    ss_beats = [by_sweep[s] for s in selected_sweeps if s in by_sweep]
    if not ss_beats:
        ss_beats = beats

    baseline_label = "Ediast (mV)" if mode == RecordingMode.PACED else "MDP (mV)"
    summary: dict[str, Any] = {
        "File Name": filename.rsplit(".", 1)[0],
        baseline_label: _safe_mean([b.ediast_mv for b in ss_beats]),
        "Peak (mV)": _safe_mean([b.peak_mv for b in ss_beats]),
        "APA (mV)": _safe_mean([b.apa_mv for b in ss_beats]),
        "dV/dt max (V/s)": _safe_mean([b.dvdt_max_vs for b in ss_beats]),
        "Negative dV/dt max (V/s)": _safe_mean([b.neg_dvdt_max_vs for b in ss_beats]),
        "TTP (ms)": _safe_mean([b.ttp_ms for b in ss_beats]),
    }

    if mode == RecordingMode.SPONTANEOUS:
        mean_rr = _safe_mean([b.rr_ms for b in ss_beats])
        summary["RR (ms)"] = mean_rr
        summary["Frequency (Hz)"] = 1000.0 / mean_rr if (np.isfinite(mean_rr) and mean_rr > 0) else float("nan")

    for pct in config.apd_values:
        summary[f"APD {pct} (ms)"] = _safe_mean([b.apds_ms.get(pct, float("nan")) for b in ss_beats])

    summary["Triangulation (ms)"] = _safe_mean([b.triangulation_ms for b in ss_beats])
    summary["SD1 (ms)"] = bvr.sd1_ms
    summary["SD2 (ms)"] = bvr.sd2_ms
    summary["SD1_SD2 Ratio"] = bvr.sd1_sd2_ratio
    summary["SS Beats (n)"] = len(ss_beats)
    summary["BVR Pairs (n)"] = bvr.n_pairs
    summary["Total Beats (n)"] = len(beats)

    # Recording-level QC warnings from steady-state beats
    warnings: list[str] = []
    if any(b.incomplete_repol for b in ss_beats):
        warnings.append("Incomplete repolarization (APD90 not reached) in one or more steady-state beats.")
    if any(b.has_ead for b in ss_beats):
        max_reb = max(b.ead_rebound_mv for b in ss_beats)
        warnings.append(f"Possible EAD detected during Phase 2–3 repolarization (rebound {max_reb:.1f} mV).")
    if any("depolarized_baseline" in b.qc_flags for b in ss_beats):
        warnings.append(
            f"Depolarized diastolic potential ({summary[baseline_label]:.1f} mV > {config.qc_ediast_max_mv:g} mV)."
        )
    if any("low_amplitude" in b.qc_flags for b in ss_beats):
        warnings.append(f"Low AP amplitude ({summary['APA (mV)']:.1f} mV < {config.qc_apa_min_mv:g} mV).")
    if any("high_dvdt_artifact" in b.qc_flags for b in ss_beats):
        warnings.append(
            f"Very high dV/dt max ({summary['dV/dt max (V/s)']:.0f} V/s > {config.qc_dvdt_max_cap_vs:g} V/s; "
            "check for stimulus artifact bleed-through)."
        )
    if len(beats) < config.sweeps_sd:
        warnings.append(
            f"Only {len(beats)} beats available for BVR (requested {config.sweeps_sd}; used {bvr.n_pairs} pairs)."
        )

    if bvr.n_pairs < len(bvr.sweeps) - 1:
        warnings.append(
            f"Sweeps without an AP interrupt the BVR window: SD1/SD2 use {bvr.n_pairs} adjacent pairs "
            f"instead of {len(bvr.sweeps) - 1}."
        )

    qc_status = "review" if warnings else "good"
    if not np.isfinite(summary.get("APD 90 (ms)", float("nan"))):
        qc_status = "review"
        if "Incomplete repolarization" not in " ".join(warnings):
            warnings.append("APD90 could not be determined for steady-state beats.")

    return summary, qc_status, warnings


# ---------------------------------------------------------------------------
# High-level recording analyzers
# ---------------------------------------------------------------------------

def analyze_paced_recording(
    rec: PacedRecording,
    config: AnalysisConfig,
) -> RecordingAnalysis:
    """Analyze all sweeps of a paced recording, select steady-state and BVR windows."""
    if rec.n_sweeps < config.sweeps:
        raise ValueError(
            f"{rec.filepath.name}: only {rec.n_sweeps} sweeps found (need >= {config.sweeps})."
        )

    beats: list[BeatResult] = []
    for s_idx in range(rec.n_sweeps):
        v = rec.sweeps_mv[:, s_idx]
        ediast = compute_ediast_paced(rec.time_ms, v, rec.stim_start_ms)
        peak_idx, _, _ = find_peak_paced(
            rec.time_ms,
            v,
            rec.stim_end_ms,
            peak_search_frac=config.peak_search_frac,
            stim_start_ms=rec.stim_start_ms,
        )
        beat = measure_single_ap(
            sweep_num=s_idx + 1,
            time_ms=rec.time_ms,
            voltage_mv=v,
            ediast_mv=ediast,
            peak_idx=peak_idx,
            config=config,
            stim_end_ms=rec.stim_end_ms,
            stim_start_ms=rec.stim_start_ms,
            abs_time_offset_ms=0.0,
            is_paced=True,
        )
        beats.append(beat)

    ss_sweeps = select_steady_state(
        beats, window_size=config.sweeps, ediast_quantile=config.ediast_quantile, config=config
    )
    # For N pairs (e.g. 30 pairs), select N+1 contiguous beats when available
    bvr_window = min(len(beats), config.sweeps_sd + 1) if len(beats) >= config.sweeps_sd + 1 else len(beats)
    bvr_sweeps = select_steady_state(
        beats, window_size=bvr_window, ediast_quantile=config.ediast_quantile, config=config
    )
    bvr = compute_bvr(beats, bvr_sweeps)

    summary, qc_status, qc_warnings = _summarize_recording(
        rec.condition, rec.filepath.name, RecordingMode.PACED, beats, ss_sweeps, bvr, config
    )

    return RecordingAnalysis(
        condition=rec.condition,
        filename=rec.filepath.name,
        filepath=str(rec.filepath),
        mode=RecordingMode.PACED,
        sampling_rate_hz=rec.sampling_rate_hz,
        si_ms=rec.si_ms,
        n_total_beats=len(beats),
        beats=beats,
        ss_sweeps=ss_sweeps,
        bvr_sweeps=bvr_sweeps,
        bvr=bvr,
        summary=summary,
        qc_status=qc_status,
        qc_warnings=qc_warnings,
        stim_start_ms=rec.stim_start_ms,
        stim_end_ms=rec.stim_end_ms,
        stim_source=rec.stim_source,
        trace_cache={
            "time_ms": rec.time_ms,
            "sweeps_mv": rec.sweeps_mv,
        },
    )


def analyze_spontaneous_recording(
    rec: SpontaneousRecording,
    config: AnalysisConfig,
) -> RecordingAnalysis:
    """Analyze a continuous (gap-free) spontaneous AP recording."""
    peaks, valleys = detect_spontaneous_peaks_and_valleys(
        rec.time_ms, rec.voltage_mv, rec.si_ms, config
    )
    if len(peaks) < 3 or len(valleys) < 2:
        raise ValueError(
            f"{rec.filepath.name}: failed to identify at least 3 spontaneous APs "
            f"(found {len(peaks)} peak(s) above {config.min_peak_height_mv:g} mV with "
            f"prominence >= {config.min_prominence_mv:g} mV)."
        )

    beats: list[BeatResult] = []
    segments: list[dict[str, Any]] = []
    n_complete = len(valleys) - 1  # each complete AP spans valley[k] .. valley[k+1] around peak[k+1]

    for k in range(n_complete):
        v1 = int(valleys[k])
        v2 = int(valleys[k + 1])
        p_global = int(peaks[k + 1])
        if v2 <= v1 + 3 or not (v1 < p_global < v2):
            continue

        seg_t_abs = rec.time_ms[v1 : v2 + 1]
        seg_t_rel = seg_t_abs - seg_t_abs[0]
        seg_v = rec.voltage_mv[v1 : v2 + 1]
        peak_local_idx = p_global - v1

        # MDP: mean of a ~1 ms window centered on the starting valley (smooths single-sample noise)
        mdp_pts = max(1, min(10, int(round(1.0 / max(rec.si_ms, 1e-6)))))
        mdp_mv = float(np.mean(seg_v[:mdp_pts]))

        # Exact matched cycle length (ms) preceding this beat: peak[k+1] - peak[k]
        rr_ms = float(rec.time_ms[peaks[k + 1]] - rec.time_ms[peaks[k]])

        beat = measure_single_ap(
            sweep_num=len(beats) + 1,
            time_ms=seg_t_rel,
            voltage_mv=seg_v,
            ediast_mv=mdp_mv,
            peak_idx=peak_local_idx,
            config=config,
            stim_end_ms=None,
            abs_time_offset_ms=float(seg_t_abs[0]),
            is_paced=False,
            rr_ms=rr_ms,
        )
        beats.append(beat)
        segments.append({
            "sweep": beat.sweep,
            "time_rel_ms": seg_t_rel,
            "time_abs_ms": seg_t_abs,
            "voltage_mv": seg_v,
            "peak_abs_ms": float(rec.time_ms[p_global]),
            "valley_abs_ms": float(rec.time_ms[v1]),
        })

    if not beats:
        raise ValueError(f"{rec.filepath.name}: no complete spontaneous AP cycles could be segmented.")

    ss_sweeps = select_steady_state(
        beats, window_size=min(config.sweeps, len(beats)), ediast_quantile=config.ediast_quantile, config=config
    )
    bvr_window = min(len(beats), config.sweeps_sd + 1) if len(beats) >= config.sweeps_sd + 1 else len(beats)
    bvr_sweeps = select_steady_state(
        beats, window_size=bvr_window, ediast_quantile=config.ediast_quantile, config=config
    )
    bvr = compute_bvr(beats, bvr_sweeps)

    active_sweeps = [b.sweep for b in beats] if config.save_mode.value == "All" else ss_sweeps
    summary, qc_status, qc_warnings = _summarize_recording(
        rec.condition, rec.filepath.name, RecordingMode.SPONTANEOUS, beats, active_sweeps, bvr, config
    )

    return RecordingAnalysis(
        condition=rec.condition,
        filename=rec.filepath.name,
        filepath=str(rec.filepath),
        mode=RecordingMode.SPONTANEOUS,
        sampling_rate_hz=rec.sampling_rate_hz,
        si_ms=rec.si_ms,
        n_total_beats=len(beats),
        beats=beats,
        ss_sweeps=active_sweeps,
        bvr_sweeps=bvr_sweeps,
        bvr=bvr,
        summary=summary,
        qc_status=qc_status,
        qc_warnings=qc_warnings,
        trace_cache={
            "time_ms": rec.time_ms,
            "voltage_mv": rec.voltage_mv,
            "peaks_idx": peaks,
            "valleys_idx": valleys,
            "segments": segments,
        },
    )
