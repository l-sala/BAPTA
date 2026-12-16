"""Publication-ready LS-theme figures for BAPTA v2.0.

Uses the vendored LS figure theme (`bapta/ls_theme/ls_theme.py` + `ls_tokens.json`):
boxed axes (all 4 spines), no grid, outward ticks, CVD-verified pastel/deep palette,
individual cell points on every summary plot, and no `bbox_inches='tight'`.
"""

from __future__ import annotations

import logging
from pathlib import Path
from typing import Any

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from .analysis import RecordingAnalysis, compute_first_derivative
from .config import AnalysisConfig, RecordingMode
from .ls_theme import ls_theme as ls

logger = logging.getLogger(__name__)

# LS Theme deep & semantic colors (from ls_tokens.json)
C_BLUE = "#005E99"
C_BLUE_PASTEL = "#7BAFEF"
C_CORAL = "#A52C33"
C_CORAL_PASTEL = "#E09994"
C_MINT = "#418E5A"
C_MINT_PASTEL = "#B7DFC0"
C_SLATE = "#4E6C7A"
C_SLATE_PASTEL = "#AEBEC6"
C_GOLD = "#997602"
C_TEAL = "#057477"
C_LILAC = "#704A84"
C_MUTED = "#8C8C8C"


def _apply_screen_style() -> None:
    ls.use("screen")


def _clean_stem(filename: str) -> str:
    return Path(filename).stem


def _save_fig(fig: plt.Figure, path: Path, dpi: int = 150) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(path, dpi=dpi)
    plt.close(fig)
    return path


# ---------------------------------------------------------------------------
# Per-recording diagnostic plots
# ---------------------------------------------------------------------------

def plot_paced_parameters(res: RecordingAnalysis, out_path: Path, config: AnalysisConfig) -> Path:
    """4-panel paced diagnostic plot: (A) SS APs + APD90, (B) Upstroke zoom, (C) dV/dt, (D) dV/dt zoom."""
    _apply_screen_style()
    time_ms = res.trace_cache["time_ms"]
    sweeps_mv = res.trace_cache["sweeps_mv"]
    by_sweep = {b.sweep: b for b in res.beats}
    ss_beats = [by_sweep[s] for s in res.ss_sweeps if s in by_sweep]

    fig, axes = plt.subplots(
        2, 2,
        figsize=(11.5, 6.6),
        gridspec_kw={"width_ratios": [1.65, 1.0]},
        constrained_layout=True,
    )
    ax_ap, ax_ap_z = axes[0, 0], axes[0, 1]
    ax_dv, ax_dv_z = axes[1, 0], axes[1, 1]

    palette = [C_BLUE, C_TEAL, C_MINT, C_GOLD, C_CORAL, C_LILAC, C_SLATE]
    peak_times = [b.peak_time_ms for b in ss_beats if np.isfinite(b.peak_time_ms)]
    zoom_right = (max(peak_times) + 6.0) if peak_times else 30.0
    zoom_left = max(0.0, (res.stim_start_ms - 3.0)) if res.stim_start_ms is not None else 0.0

    neg_dv_vals: list[float] = []
    pos_dv_vals: list[float] = []

    for idx, b in enumerate(ss_beats):
        col = palette[idx % len(palette)]
        v = sweeps_mv[:, b.sweep - 1]
        t_d, dv = compute_first_derivative(time_ms, v, filter_mode=config.dvdt_filter)

        lbl = f"Sweep {b.sweep}" if idx < 5 else None
        ax_ap.plot(time_ms, v, color=col, linewidth=1.1, alpha=0.9, label=lbl)
        ax_ap_z.plot(time_ms, v, color=col, linewidth=1.2, alpha=0.9)

        apd90 = b.apds_ms.get(90, float("nan"))
        apd90_v = b.apds_mv.get(90, float("nan"))
        if np.isfinite(apd90) and np.isfinite(apd90_v):
            ax_ap.scatter(
                [b.peak_time_ms + apd90], [apd90_v],
                color="#000000", s=22, zorder=5,
                label="APD90" if idx == 0 else None,
            )

        ax_dv.plot(t_d, dv, color=col, linewidth=0.95, alpha=0.85)
        ax_dv_z.plot(t_d, dv, color=col, linewidth=1.1, alpha=0.9)

        if np.isfinite(b.neg_dvdt_max_time_ms) and np.isfinite(b.neg_dvdt_max_vs):
            ax_dv.scatter(
                [b.neg_dvdt_max_time_ms], [b.neg_dvdt_max_vs],
                color=C_CORAL, edgecolor="#000000", linewidth=0.5, s=26, zorder=5,
                label="-dV/dt max" if idx == 0 else None,
            )
            neg_dv_vals.append(b.neg_dvdt_max_vs)

        if np.isfinite(b.dvdt_max_time_ms) and np.isfinite(b.dvdt_max_vs):
            ax_dv_z.scatter(
                [b.dvdt_max_time_ms], [b.dvdt_max_vs],
                color="#000000", s=24, zorder=5,
                label="dV/dt max" if idx == 0 else None,
            )
            pos_dv_vals.append(b.dvdt_max_vs)

    if res.stim_end_ms is not None and res.stim_end_ms > 0:
        for ax in (ax_ap_z, ax_dv_z):
            ax.axvline(res.stim_end_ms, color=C_MUTED, linestyle="--", linewidth=0.8, label="Stim end")

    # Panel A: Full AP
    ax_ap.set_title(f"A  Steady-state APs — {res.filename}", loc="left", fontweight="bold")
    ax_ap.set_xlabel("Time (ms)")
    ax_ap.set_ylabel("Voltage (mV)")
    ax_ap.legend(frameon=False, fontsize=8, loc="upper right")

    # Panel B: Upstroke zoom
    ax_ap_z.set_title("B  Upstroke detail", loc="left", fontweight="bold")
    ax_ap_z.set_xlim(zoom_left, zoom_right)
    ax_ap_z.set_xlabel("Time (ms)")
    ax_ap_z.set_ylabel("Voltage (mV)")

    # Panel C: Full dV/dt focused on repolarization velocity
    ax_dv.set_title("C  Repolarization velocity (-dV/dt max)", loc="left", fontweight="bold")
    ax_dv.axhline(0.0, color=C_MUTED, linewidth=0.6, linestyle=":")
    if neg_dv_vals:
        lim = max(abs(min(neg_dv_vals)) * 2.5, 5.0)
        ax_dv.set_ylim(-lim, lim * 0.6)
    ax_dv.set_xlabel("Time (ms)")
    ax_dv.set_ylabel("dV/dt (V/s)")
    ax_dv.legend(frameon=False, fontsize=8, loc="lower right")

    # Panel D: Upstroke dV/dt zoom
    ax_dv_z.set_title("D  Upstroke velocity (dV/dt max)", loc="left", fontweight="bold")
    ax_dv_z.set_xlim(zoom_left, zoom_right)
    if pos_dv_vals:
        ymax = max(pos_dv_vals) * 1.25
        ax_dv_z.set_ylim(-max(20.0, ymax * 0.15), max(30.0, ymax))
    ax_dv_z.set_xlabel("Time (ms)")
    ax_dv_z.set_ylabel("dV/dt (V/s)")
    ax_dv_z.legend(frameon=False, fontsize=8, loc="upper right")

    return _save_fig(fig, out_path, dpi=150)


def plot_steady_state_selection(res: RecordingAnalysis, out_path: Path, config: AnalysisConfig) -> Path:
    """2-panel steady-state selection plot: APD90 and Ediast/MDP across all sweeps."""
    _apply_screen_style()
    sweeps = np.array([b.sweep for b in res.beats], dtype=int)
    apd90 = np.array([b.apds_ms.get(90, float("nan")) for b in res.beats], dtype=float)
    ediast = np.array([b.ediast_mv for b in res.beats], dtype=float)

    ss_set = set(res.ss_sweeps)
    bvr_set = set(res.bvr_sweeps)
    ss_mask = np.array([s in ss_set for s in sweeps], dtype=bool)
    bvr_mask = np.array([s in bvr_set for s in sweeps], dtype=bool)

    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(7.6, 5.8), sharex=True, constrained_layout=True)

    # APD90 time course
    ax1.plot(sweeps, apd90, color=C_SLATE_PASTEL, linewidth=0.9, zorder=1)
    ax1.scatter(sweeps, apd90, color=C_SLATE, s=16, alpha=0.65, label="All sweeps", zorder=2)
    if np.any(bvr_mask):
        ax1.scatter(sweeps[bvr_mask], apd90[bvr_mask], color=C_MINT, s=26, label="BVR window (SD1/SD2)", zorder=3)
    if np.any(ss_mask):
        ax1.scatter(sweeps[ss_mask], apd90[ss_mask], color=C_CORAL, edgecolor="#000000", linewidth=0.5, s=36, label="Steady-state average", zorder=4)
    ax1.set_title(f"Steady-state selection — {res.filename}", loc="left", fontweight="bold")
    ax1.set_ylabel("APD90 (ms)")
    ax1.legend(frameon=False, fontsize=8, loc="best")

    # Ediast / MDP time course
    baseline_label = "Ediast (mV)" if res.mode == RecordingMode.PACED else "MDP (mV)"
    ax2.plot(sweeps, ediast, color=C_SLATE_PASTEL, linewidth=0.9, zorder=1)
    ax2.scatter(sweeps, ediast, color=C_SLATE, s=16, alpha=0.65, zorder=2)
    if np.any(bvr_mask):
        ax2.scatter(sweeps[bvr_mask], ediast[bvr_mask], color=C_MINT, s=26, zorder=3)
    if np.any(ss_mask):
        ax2.scatter(sweeps[ss_mask], ediast[ss_mask], color=C_CORAL, edgecolor="#000000", linewidth=0.5, s=36, zorder=4)
    ax2.set_xlabel("Sweep / Beat (n)")
    ax2.set_ylabel(baseline_label)

    return _save_fig(fig, out_path, dpi=150)


def plot_apd_values(res: RecordingAnalysis, out_path: Path, config: AnalysisConfig) -> Path:
    """Multi-panel plot of selected APD percentages across steady-state beats."""
    _apply_screen_style()
    by_sweep = {b.sweep: b for b in res.beats}
    ss_beats = [by_sweep[s] for s in res.ss_sweeps if s in by_sweep]
    apds = list(config.apd_values)
    n_panels = len(apds)

    fig, axes = plt.subplots(
        1, n_panels,
        figsize=(max(4.5, 2.0 * n_panels), 3.0),
        constrained_layout=True,
        squeeze=False,
    )
    palette = [C_BLUE, C_TEAL, C_MINT, C_GOLD, C_CORAL, C_LILAC, C_SLATE]
    xs = [b.sweep for b in ss_beats]

    for idx, pct in enumerate(apds):
        ax = axes[0, idx]
        ys = [b.apds_ms.get(pct, float("nan")) for b in ss_beats]
        col = palette[idx % len(palette)]
        ax.plot(xs, ys, color=col, linewidth=1.1, alpha=0.8)
        ax.scatter(xs, ys, color=col, edgecolor="#000000", linewidth=0.45, s=26, zorder=4)
        ax.set_title(f"APD{pct}", fontsize=10, fontweight="bold")
        ax.set_xlabel("Beat (n)")
        if idx == 0:
            ax.set_ylabel("Duration (ms)")

    fig.suptitle(f"Steady-state APD values — {res.filename}", fontsize=10.5, fontweight="bold")
    return _save_fig(fig, out_path, dpi=150)


def plot_bvr_poincare(res: RecordingAnalysis, out_path: Path) -> Path:
    """Poincare plot of APD90(n) vs APD90(n+1) with SD1/SD2 annotation."""
    _apply_screen_style()
    fig, ax = plt.subplots(figsize=(4.4, 4.4), constrained_layout=True)

    bvr = res.bvr
    if bvr.n_pairs > 0:
        x = bvr.apd90_n
        y = bvr.apd90_n1
        lo = min(float(np.min(x)), float(np.min(y)))
        hi = max(float(np.max(x)), float(np.max(y)))
        pad = max(5.0, (hi - lo) * 0.25)
        ax_lo = max(0.0, lo - pad)
        ax_hi = hi + pad

        ax.plot([ax_lo, ax_hi], [ax_lo, ax_hi], color=C_MUTED, linestyle=":", linewidth=0.9, zorder=1)
        ax.plot(x, y, color=C_CORAL, linestyle="--", linewidth=0.9, alpha=0.7, zorder=2)
        ax.scatter(x, y, color=C_BLUE, edgecolor="#000000", linewidth=0.45, s=28, alpha=0.9, zorder=3)
        ax.set_xlim(ax_lo, ax_hi)
        ax.set_ylim(ax_lo, ax_hi)
        ax.set_aspect("equal", adjustable="box")

        note = (
            f"SD1 = {bvr.sd1_ms:.2f} ms\n"
            f"SD2 = {bvr.sd2_ms:.2f} ms\n"
            f"SD1/SD2 = {bvr.sd1_sd2_ratio:.2f}\n"
            f"n = {bvr.n_pairs} pairs"
        )
        ax.text(
            0.05, 0.95, note,
            transform=ax.transAxes, va="top", ha="left", fontsize=8.5,
            bbox={"facecolor": "#FFFFFF", "edgecolor": "#D1D5DB", "boxstyle": "round,pad=0.35"},
        )
    else:
        ax.text(0.5, 0.5, "Insufficient beats for BVR", ha="center", va="center", transform=ax.transAxes)

    ax.set_title(f"Poincaré plot — {res.filename}", loc="left", fontsize=10, fontweight="bold")
    ax.set_xlabel(r"$\mathrm{APD}_{90,n}$ (ms)")
    ax.set_ylabel(r"$\mathrm{APD}_{90,n+1}$ (ms)")
    return _save_fig(fig, out_path, dpi=150)


def plot_spontaneous_gap_free(res: RecordingAnalysis, out_path: Path, config: AnalysisConfig) -> Path:
    """Full spontaneous continuous recording with peaks, MDPs, and APD90 markers."""
    _apply_screen_style()
    time_ms = res.trace_cache["time_ms"]
    voltage_mv = res.trace_cache["voltage_mv"]
    peaks_idx = res.trace_cache["peaks_idx"]
    valleys_idx = res.trace_cache["valleys_idx"]

    fig, ax = plt.subplots(figsize=(11.5, 4.4), constrained_layout=True)

    # Downsample display trace gently if > 60,000 points for crisp fast rendering
    step = max(1, len(time_ms) // 60000)
    ax.plot(time_ms[::step] / 1000.0, voltage_mv[::step], color="#111827", linewidth=0.75, zorder=1)

    if len(peaks_idx) > 0:
        ax.scatter(
            time_ms[peaks_idx] / 1000.0, voltage_mv[peaks_idx],
            color=C_CORAL, edgecolor="#000000", linewidth=0.4, s=24, zorder=4, label="Peaks",
        )
    if len(valleys_idx) > 0:
        ax.scatter(
            time_ms[valleys_idx] / 1000.0, voltage_mv[valleys_idx],
            color=C_TEAL, edgecolor="#000000", linewidth=0.4, s=22, zorder=4, label="MDP",
        )

    apd90_t = [b.apds_abs_time_ms.get(90, float("nan")) / 1000.0 for b in res.beats]
    apd90_v = [b.apds_mv.get(90, float("nan")) for b in res.beats]
    valid_a = [(t, v) for t, v in zip(apd90_t, apd90_v) if np.isfinite(t) and np.isfinite(v)]
    if valid_a:
        ax.scatter(
            [p[0] for p in valid_a], [p[1] for p in valid_a],
            color=C_BLUE, s=16, zorder=5, label="APD90",
        )

    ax.axhline(config.min_peak_height_mv, color=C_MUTED, linestyle="--", linewidth=0.75, label="Threshold")
    vmin, vmax = float(np.nanmin(voltage_mv)), float(np.nanmax(voltage_mv))
    span = max(20.0, vmax - vmin)
    ax.set_ylim(vmin - 0.06 * span, vmax + 0.16 * span)
    ax.set_title(f"Spontaneous gap-free trace — {res.filename}", loc="left", fontweight="bold")
    ax.set_xlabel("Time (s)")
    ax.set_ylabel("Voltage (mV)")
    ax.legend(frameon=False, fontsize=8, ncol=4, loc="upper right")
    return _save_fig(fig, out_path, dpi=150)


def plot_spontaneous_overlaid(res: RecordingAnalysis, out_path: Path) -> Path:
    """Overlay all segmented spontaneous APs with steady-state beats highlighted."""
    _apply_screen_style()
    segments = res.trace_cache.get("segments", [])
    ss_set = set(res.ss_sweeps)

    fig, ax = plt.subplots(figsize=(8.0, 4.4), constrained_layout=True)

    other_plotted = False
    ss_plotted = False
    for seg in segments:
        t_rel = seg["time_rel_ms"]
        v = seg["voltage_mv"]
        if seg["sweep"] in ss_set:
            ax.plot(
                t_rel, v, color=C_BLUE, linewidth=1.25, alpha=0.9, zorder=3,
                label="Steady-state APs" if not ss_plotted else None,
            )
            ss_plotted = True
        else:
            ax.plot(
                t_rel, v, color=C_SLATE_PASTEL, linewidth=0.75, alpha=0.35, zorder=1,
                label="Other APs" if not other_plotted else None,
            )
            other_plotted = True

    ax.set_title(f"Overlaid spontaneous APs ({len(segments)} beats) — {res.filename}", loc="left", fontweight="bold")
    ax.set_xlabel("Relative time from MDP (ms)")
    ax.set_ylabel("Voltage (mV)")
    ax.legend(frameon=False, fontsize=8, loc="upper right")
    return _save_fig(fig, out_path, dpi=150)


def plot_error_trace(
    filepath: Path,
    error_message: str,
    out_path: Path,
    time_ms: np.ndarray | None = None,
    voltage_mv: np.ndarray | None = None,
    threshold_mv: float | None = None,
) -> Path:
    """Diagnostic plot saved when a recording fails analysis."""
    _apply_screen_style()
    fig, ax = plt.subplots(figsize=(9.5, 4.2), constrained_layout=True)
    if time_ms is not None and voltage_mv is not None and len(time_ms) > 1:
        if voltage_mv.ndim == 2:
            n_show = min(voltage_mv.shape[1], 15)
            for i in range(n_show):
                ax.plot(time_ms, voltage_mv[:, i], linewidth=0.75, alpha=0.6)
        else:
            step = max(1, len(time_ms) // 40000)
            ax.plot(time_ms[::step], voltage_mv[::step], color=C_SLATE, linewidth=0.8)
        if threshold_mv is not None:
            ax.axhline(threshold_mv, color=C_CORAL, linestyle="--", linewidth=0.9, label=f"Threshold ({threshold_mv:g} mV)")
            ax.legend(frameon=False, fontsize=8)
        ax.set_xlabel("Time (ms)")
        ax.set_ylabel("Voltage (mV)")
    else:
        ax.text(0.5, 0.5, f"Could not plot trace:\n{error_message}", ha="center", va="center", transform=ax.transAxes)
    ax.set_title(f"Analysis failed — {filepath.name}\n{error_message}", loc="left", fontsize=9.5, color=C_CORAL, fontweight="bold")
    return _save_fig(fig, out_path, dpi=150)


def generate_recording_plots(
    res: RecordingAnalysis,
    img_dir: Path,
    config: AnalysisConfig,
) -> dict[str, Path]:
    """Generate all diagnostic PNG figures for a single analyzed recording."""
    stem = _clean_stem(res.filename)
    out: dict[str, Path] = {}
    if res.mode == RecordingMode.PACED:
        out["ap_parameters"] = plot_paced_parameters(res, img_dir / f"{stem}_AP_Parameters.png", config)
        out["ss_selection"] = plot_steady_state_selection(res, img_dir / f"{stem}_SS_Selection.png", config)
        out["apd_values"] = plot_apd_values(res, img_dir / f"{stem}_APD_Values.png", config)
        out["bvr_apd90"] = plot_bvr_poincare(res, img_dir / f"{stem}_BVR_APD90.png")
    else:
        out["gap_free"] = plot_spontaneous_gap_free(res, img_dir / f"{stem}_Gap_Free.png", config)
        out["ap_overlaid"] = plot_spontaneous_overlaid(res, img_dir / f"{stem}_AP_Overlaid.png")
        out["ss_selection"] = plot_steady_state_selection(res, img_dir / f"{stem}_SS_Selection.png", config)
        out["apd_values"] = plot_apd_values(res, img_dir / f"{stem}_APD_Values.png", config)
        out["bvr_apd90"] = plot_bvr_poincare(res, img_dir / f"{stem}_BVR_APD90.png")
    return out


# ---------------------------------------------------------------------------
# Per-condition LS-theme summary plots (PNG + editable vector PDF)
# ---------------------------------------------------------------------------

def generate_summary_plots(
    combined_wide: pd.DataFrame,
    plots_dir: Path,
    mode: RecordingMode,
) -> dict[str, dict[str, Path]]:
    """Render publication LS-theme dotplots (individual cells + mean crossbar + SE) per condition.

    Returns dict mapping plot_key -> {"png": Path, "pdf": Path, "title": str}.
    """
    plots_dir.mkdir(parents=True, exist_ok=True)
    if combined_wide.empty or "Folder" not in combined_wide.columns:
        return {}

    conditions = list(dict.fromkeys(combined_wide["Folder"].astype(str).tolist()))
    if not conditions:
        return {}

    baseline_col = "Ediast (mV)" if mode == RecordingMode.PACED else "MDP (mV)"
    metrics: list[tuple[str, str, str]] = [
        ("APD 90 (ms)", "APD90 (ms)", "APD90"),
        ("APA (mV)", "APA (mV)", "APA"),
        (baseline_col, baseline_col, "Baseline"),
        ("dV/dt max (V/s)", "dV/dt max (V/s)", "dVdt_max"),
        ("Triangulation (ms)", "Triangulation (ms)", "Triangulation"),
        ("Frequency (Hz)" if mode == RecordingMode.SPONTANEOUS else "SD1 (ms)",
         "Frequency (Hz)" if mode == RecordingMode.SPONTANEOUS else "SD1 (ms)",
         "Frequency" if mode == RecordingMode.SPONTANEOUS else "SD1"),
    ]
    metrics = [m for m in metrics if m[0] in combined_wide.columns]
    if not metrics:
        return {}

    # CVD-safe palette choice: use LS theme deep palette when <= 6 conditions, else slate
    if len(conditions) <= 6:
        colors = list(ls.palette(len(conditions), tier="deep"))
    else:
        colors = [C_BLUE] * len(conditions)

    def _draw_dot_panel(ax: plt.Axes, col_name: str, ylabel: str, panel_title: str) -> None:
        data_dict: dict[str, np.ndarray] = {}
        for cond in conditions:
            sub = combined_wide.loc[combined_wide["Folder"] == cond, col_name]
            vals = pd.to_numeric(sub, errors="coerce").dropna().to_numpy(dtype=float)
            data_dict[cond] = vals
        ls.dotplot(ax, data_dict, order=conditions, colors=colors, error="se")
        ax.set_ylabel(ylabel)
        ax.set_title(panel_title, loc="left", fontweight="bold")
        if len(conditions) >= 3 or any(len(c) > 12 for c in conditions):
            ax.tick_params(axis="x", labelrotation=25)
            for tick in ax.get_xticklabels():
                tick.set_ha("right")

    generated: dict[str, dict[str, Any]] = {}

    # 1. Multi-panel overview (2x3) in print/screen LS style
    ls.use("screen")
    n_m = len(metrics)
    ncols = 3 if n_m >= 3 else n_m
    nrows = int(np.ceil(n_m / ncols))
    fig, axes = plt.subplots(
        nrows, ncols,
        figsize=(min(13.0, 4.1 * ncols), 3.6 * nrows),
        constrained_layout=True,
        squeeze=False,
    )
    tags = "ABCDEFGH"
    for idx, (col_name, ylabel, short) in enumerate(metrics):
        r, c = divmod(idx, ncols)
        _draw_dot_panel(axes[r, c], col_name, ylabel, f"{tags[idx]}  {short.replace('_', ' ')}")
    for idx in range(n_m, nrows * ncols):
        r, c = divmod(idx, ncols)
        axes[r, c].axis("off")

    png_ov = plots_dir / "summary_overview.png"
    pdf_ov = plots_dir / "summary_overview.pdf"
    fig.savefig(png_ov, dpi=180)
    fig.savefig(pdf_ov)
    plt.close(fig)
    generated["overview"] = {"png": png_ov, "pdf": pdf_ov, "title": "Condition overview (all key AP parameters)"}

    # 2. Individual focused publication plots for primary parameters (APD90, dV/dt max, Triangulation)
    ls.use("print_large")
    for col_name, ylabel, short in metrics[:4]:
        w_mm = max(95.0, min(183.0, 42.0 + 26.0 * len(conditions)))
        fig_s, ax_s = plt.subplots(figsize=ls.figsize(width_mm=w_mm, aspect=0.72), constrained_layout=True)
        _draw_dot_panel(ax_s, col_name, ylabel, ylabel)
        png_p = plots_dir / f"summary_{short}.png"
        pdf_p = plots_dir / f"summary_{short}.pdf"
        fig_s.savefig(png_p, dpi=180)
        fig_s.savefig(pdf_p)
        plt.close(fig_s)
        generated[short] = {"png": png_p, "pdf": pdf_p, "title": ylabel}

    return generated
