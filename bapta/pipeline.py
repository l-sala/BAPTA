"""Batch pipeline, tidy CSV export, representative trace alignment, and QC rebuild."""

from __future__ import annotations

import json
import logging
import shlex
import threading
import time
from datetime import datetime
from pathlib import Path
from typing import Any, Callable

import numpy as np
import pandas as pd

from . import __version__
from .analysis import RecordingAnalysis, analyze_paced_recording, analyze_spontaneous_recording
from .config import AnalysisConfig, RecordingMode
from .io import (
    discover_recordings,
    load_paced_recording,
    load_spontaneous_recording,
    parse_condition_tokens,
)
from .plots import generate_recording_plots, generate_summary_plots, plot_error_trace
from .report import build_html_report, build_pdf_report

logger = logging.getLogger(__name__)

ProgressCallback = Callable[[int, int, str, dict[str, Any] | None], None]


# ---------------------------------------------------------------------------
# Per-recording CSV exports (backwards-compatible + enriched All_Beats table)
# ---------------------------------------------------------------------------

def _export_recording_tables(
    res: RecordingAnalysis,
    cond_dir: Path,
    config: AnalysisConfig,
) -> None:
    stem = Path(res.filename).stem
    ss_set = set(res.ss_sweeps)
    selected = [b for b in res.beats if b.sweep in ss_set] if config.save_mode.value == "SS" else res.beats
    if not selected:
        selected = res.beats

    def _write(sub: str, fname: str, df: pd.DataFrame) -> None:
        d = cond_dir / sub
        d.mkdir(parents=True, exist_ok=True)
        df.to_csv(d / fname, index=False)

    # Baseline (Ediast or MDP)
    if res.mode == RecordingMode.PACED:
        _write("Ediast", f"{stem} Ediast.csv", pd.DataFrame({
            "Sweep (n)": [b.sweep for b in selected],
            "Ediast (mV)": [b.ediast_mv for b in selected],
        }))
    else:
        _write("MDP", f"{stem} MDP.csv", pd.DataFrame({
            "Sweep (n)": [b.sweep for b in selected],
            "MDP (mV)": [b.ediast_mv for b in selected],
        }))
        _write("RR", f"{stem} RR.csv", pd.DataFrame({
            "Sweep (n)": [b.sweep for b in selected],
            "RR (ms)": [b.rr_ms for b in selected],
            "Frequency (Hz)": [b.freq_hz for b in selected],
        }))

    _write("Peak", f"{stem} Peak.csv", pd.DataFrame({
        "Sweep (n)": [b.sweep for b in selected],
        "Peak x (ms)": [b.peak_time_ms for b in selected],
        "Peak y (mV)": [b.peak_mv for b in selected],
    }))
    _write("APA", f"{stem} APA.csv", pd.DataFrame({
        "Sweep (n)": [b.sweep for b in selected],
        "APA (mV)": [b.apa_mv for b in selected],
    }))
    _write("dVdt_max", f"{stem} dVdt_max.csv", pd.DataFrame({
        "Sweep (n)": [b.sweep for b in selected],
        "dV/dt max x (ms)": [b.dvdt_max_time_ms for b in selected],
        "dV/dt max y (V/s)": [b.dvdt_max_vs for b in selected],
    }))
    _write("Negative_dVdt_max", f"{stem} Negative dVdt_max.csv", pd.DataFrame({
        "Sweep (n)": [b.sweep for b in selected],
        "Negative dV/dt max x (ms)": [b.neg_dvdt_max_time_ms for b in selected],
        "Negative dV/dt max y (V/s)": [b.neg_dvdt_max_vs for b in selected],
    }))

    apd_rows = []
    for b in selected:
        for pct in config.apd_values:
            row = {
                "Sweep (n)": b.sweep,
                "APD": f"APD {pct}",
                "APD value (ms)": b.apds_ms.get(pct, float("nan")),
                "APD value (mV)": b.apds_mv.get(pct, float("nan")),
            }
            if res.mode == RecordingMode.SPONTANEOUS:
                row["APD Absolute Time (ms)"] = b.apds_abs_time_ms.get(pct, float("nan"))
            apd_rows.append(row)
    _write("APD", f"{stem}.csv", pd.DataFrame(apd_rows))

    # Full beat-by-beat tidy table (includes TTP, Triangulation, EAD & QC flags)
    beat_rows = []
    for b in res.beats:
        br: dict[str, Any] = {
            "Sweep (n)": b.sweep,
            "In_SS": b.sweep in ss_set,
            "In_BVR": b.sweep in set(res.bvr_sweeps),
            "Baseline (mV)": b.ediast_mv,
            "Peak Time (ms)": b.peak_time_ms,
            "Peak (mV)": b.peak_mv,
            "APA (mV)": b.apa_mv,
            "dV/dt max (V/s)": b.dvdt_max_vs,
            "Negative dV/dt max (V/s)": b.neg_dvdt_max_vs,
            "TTP (ms)": b.ttp_ms,
            "Triangulation (ms)": b.triangulation_ms,
        }
        if res.mode == RecordingMode.SPONTANEOUS:
            br["RR (ms)"] = b.rr_ms
            br["Frequency (Hz)"] = b.freq_hz
        for pct in config.apd_values:
            br[f"APD {pct} (ms)"] = b.apds_ms.get(pct, float("nan"))
        br["EAD_Suspected"] = b.has_ead
        br["EAD_Rebound (mV)"] = round(b.ead_rebound_mv, 2)
        br["Incomplete_Repol"] = b.incomplete_repol
        br["QC_Flags"] = ";".join(b.qc_flags)
        beat_rows.append(br)
    _write("All_Beats", f"{stem}_beats.csv", pd.DataFrame(beat_rows))

    # Representative traces
    if config.save_representatives:
        if res.mode == RecordingMode.PACED:
            time_ms = res.trace_cache["time_ms"]
            sweeps_mv = res.trace_cache["sweeps_mv"]
            rep_dict: dict[str, Any] = {"Time (ms)": time_ms}
            for s in res.ss_sweeps:
                if 1 <= s <= sweeps_mv.shape[1]:
                    rep_dict[f"Sweep {s}. Voltage (mV)"] = sweeps_mv[:, s - 1]
            _write("Representative_Traces", f"{stem} Representative_Traces.csv", pd.DataFrame(rep_dict))
        else:
            segs = [s for s in res.trace_cache.get("segments", []) if s["sweep"] in ss_set]
            if segs:
                max_len = max(len(s["time_rel_ms"]) for s in segs)
                t_grid = np.arange(max_len, dtype=float) * res.si_ms
                rep_dict = {"Time (ms)": t_grid}
                for seg in segs:
                    arr = np.full(max_len, np.nan, dtype=float)
                    arr[: len(seg["voltage_mv"])] = seg["voltage_mv"]
                    rep_dict[f"Sweep {seg['sweep']}"] = arr
                _write("Representative_Traces", f"{stem} Representative_Traces.csv", pd.DataFrame(rep_dict))


def _export_condition_aligned_representatives(
    cond: str,
    cond_dir: Path,
    active_stems: list[str],
) -> None:
    """Export combined, dV/dt-aligned, and Ediast-normalized representative AP traces per condition."""
    rep_dir = cond_dir / "Representative_Traces"
    dvdt_dir = cond_dir / "dVdt_max"
    if not rep_dir.is_dir() or not active_stems:
        return

    traces: list[tuple[str, np.ndarray, np.ndarray, float]] = []
    for stem in active_stems:
        rep_file = rep_dir / f"{stem} Representative_Traces.csv"
        dvdt_file = dvdt_dir / f"{stem} dVdt_max.csv"
        if not rep_file.exists():
            continue
        df_rep = pd.read_csv(rep_file)
        if df_rep.shape[1] < 2:
            continue
        t = df_rep.iloc[:, 0].to_numpy(dtype=float)
        v = df_rep.iloc[:, 1].to_numpy(dtype=float)
        valid = np.isfinite(t) & np.isfinite(v)
        t, v = t[valid], v[valid]
        if len(t) < 10:
            continue
        dv_t = float("nan")
        if dvdt_file.exists():
            df_dv = pd.read_csv(dvdt_file)
            if not df_dv.empty and df_dv.shape[1] >= 2:
                dv_t = float(df_dv.iloc[0, 1])
        traces.append((stem, t, v, dv_t))

    if not traces:
        return

    # Common time grid using the coarsest sampling interval and the longest duration. Shorter
    # traces are left blank after their end, so one short recording does not cut the others.
    si_max = max(float(np.median(np.diff(t))) for _, t, _, _ in traces if len(t) > 1)
    t_end = max(float(t[-1]) for _, t, _, _ in traces)
    if si_max <= 0 or t_end <= 0:
        return
    common_t = np.arange(0.0, t_end + 1e-9, si_max)

    raw_cols: dict[str, Any] = {"Time (ms)": common_t}
    for stem, t, v, _ in traces:
        raw_cols[stem] = np.interp(common_t, t, v, right=np.nan)
    pd.DataFrame(raw_cols).to_csv(cond_dir / f"{cond} Representatives APs.csv", index=False)

    # Align traces by dV/dt_max time
    valid_dv = [dv_t for _, _, _, dv_t in traces if np.isfinite(dv_t)]
    if valid_dv:
        ref_t = max(valid_dv)
        aligned_cols: dict[str, Any] = {"Time (ms)": common_t}
        ediast_vals: list[float] = []
        for stem, t, v, dv_t in traces:
            shift = (ref_t - dv_t) if np.isfinite(dv_t) else 0.0
            interp_v = np.interp(common_t - shift, t, v, left=np.nan, right=np.nan)
            aligned_cols[stem] = interp_v
            ediast_vals.append(float(np.mean(v[: min(10, len(v))])))
        df_aligned = pd.DataFrame(aligned_cols)
        df_aligned.to_csv(cond_dir / f"{cond} dV.dt Aligned Representatives APs.csv", index=False)

        # Normalize Ediast across aligned traces to the condition mean Ediast
        mean_ediast = float(np.nanmean(ediast_vals))
        norm_cols: dict[str, Any] = {"Time (ms)": common_t}
        for idx, (stem, _, _, _) in enumerate(traces):
            norm_cols[stem] = df_aligned[stem].to_numpy(dtype=float) - (ediast_vals[idx] - mean_ediast)
        pd.DataFrame(norm_cols).to_csv(
            cond_dir / f"{cond} dV.dt & Ediast Aligned Representatives APs.csv", index=False
        )


# ---------------------------------------------------------------------------
# Combined tables & fast QC rebuild
# ---------------------------------------------------------------------------

def _write_combined_tables(run_dir: Path, qc_records: list[dict[str, Any]], config: AnalysisConfig) -> pd.DataFrame:
    """Write per-condition Mean Values CSVs + Combined Mean Values (wide & tidy long) for active recordings."""
    analyses_dir = run_dir / "analyses"
    analyses_dir.mkdir(parents=True, exist_ok=True)

    active = [r for r in qc_records if r.get("status") != "failed" and not r.get("excluded") and r.get("summary")]
    if not active:
        pd.DataFrame().to_csv(analyses_dir / "Combined Mean Values_wide.csv", index=False)
        pd.DataFrame().to_csv(analyses_dir / "Combined Mean Values.csv", index=False)
        return pd.DataFrame()

    # Determine max condition token count cleanly across ALL active conditions (fixes v1 bug!)
    max_tokens = max(len(parse_condition_tokens(r["condition"])) for r in active)
    cond_cols = [f"Condition {i + 1}" for i in range(max_tokens)]

    by_cond: dict[str, list[dict[str, Any]]] = {}
    for r in active:
        by_cond.setdefault(r["condition"], []).append(r)

    all_rows: list[dict[str, Any]] = []
    for cond, recs in by_cond.items():
        cond_dir = analyses_dir / cond
        cond_dir.mkdir(parents=True, exist_ok=True)
        cond_df = pd.DataFrame([r["summary"] for r in recs])
        cond_df.to_csv(cond_dir / f"{cond} Mean Values.csv", index=False)

        if config.save_representatives:
            stems = [Path(r["filename"]).stem for r in recs]
            _export_condition_aligned_representatives(cond, cond_dir, stems)

        tokens = parse_condition_tokens(cond)
        for r in recs:
            row = dict(r["summary"])
            row["Folder"] = cond
            for i in range(max_tokens):
                row[f"Condition {i + 1}"] = tokens[i] if i < len(tokens) else ""
            all_rows.append(row)

    df_wide = pd.DataFrame(all_rows)
    df_wide.to_csv(analyses_dir / "Combined Mean Values_wide.csv", index=False)

    id_vars = ["File Name", "Folder"] + cond_cols
    value_vars = [c for c in df_wide.columns if c not in id_vars]
    df_long = df_wide.melt(id_vars=id_vars, value_vars=value_vars, var_name="Parameter", value_name="Value")
    df_long.to_csv(analyses_dir / "Combined Mean Values.csv", index=False)
    return df_wide


def rebuild_run_outputs(run_dir: Path) -> dict[str, Any]:
    """Rebuild combined tables, LS summary plots, HTML & PDF reports after manual QC changes."""
    run_info_path = run_dir / "run_info.json"
    qc_path = run_dir / "qc_state.json"
    run_info = json.loads(run_info_path.read_text(encoding="utf-8"))
    qc_state = json.loads(qc_path.read_text(encoding="utf-8"))
    config = AnalysisConfig.from_dict(run_info["config"])

    df_wide = _write_combined_tables(run_dir, qc_state.get("recordings", []), config)

    summary_plots = {}
    plots_dir = run_dir / "plots"
    if plots_dir.is_dir():
        for old in plots_dir.glob("summary_*"):
            old.unlink(missing_ok=True)
    if config.generate_plots and not df_wide.empty:
        raw_plots = generate_summary_plots(df_wide, plots_dir, config.recording_mode)
        summary_plots = {
            k: {
                "png": str(v["png"].relative_to(run_dir)),
                "pdf": str(v["pdf"].relative_to(run_dir)),
                "title": v["title"],
            }
            for k, v in raw_plots.items()
        }
    qc_state["summary_plots"] = summary_plots
    qc_state["updated_at"] = datetime.now().strftime("%Y-%m-%d %H:%M:%S")
    qc_path.write_text(json.dumps(qc_state, indent=2), encoding="utf-8")

    if config.generate_report:
        build_html_report(run_dir)
        build_pdf_report(run_dir)

    return qc_state


# ---------------------------------------------------------------------------
# Full batch run
# ---------------------------------------------------------------------------

def run_batch_analysis(
    config: AnalysisConfig,
    progress_cb: ProgressCallback | None = None,
    cancel_event: threading.Event | None = None,
) -> dict[str, Any]:
    """Execute a complete BAPTA batch analysis and return run metadata + QC state."""
    t0 = time.monotonic()
    started_at = datetime.now().strftime("%Y-%m-%d %H:%M:%S")

    run_dir = Path(config.output_path)
    run_dir.mkdir(parents=True, exist_ok=True)
    analyses_dir = run_dir / "analyses"
    img_dir = run_dir / "img"
    error_dir = run_dir / "error"
    analyses_dir.mkdir(parents=True, exist_ok=True)

    discovered = discover_recordings(config.data_path, config.file_format)
    if not discovered:
        raise FileNotFoundError(
            f"No {config.file_format.value} recordings found in {config.data_path}."
        )

    total = len(discovered)
    qc_records: list[dict[str, Any]] = []
    error_rows: list[dict[str, Any]] = []
    cancelled = False

    for idx, disc in enumerate(discovered, start=1):
        if cancel_event is not None and cancel_event.is_set():
            cancelled = True
            break

        cond = disc.condition
        fp = disc.filepath
        rec_id = f"{cond}/{fp.name}"

        if progress_cb is not None:
            progress_cb(idx - 1, total, f"Analyzing {rec_id}", None)

        rec_time_ms: np.ndarray | None = None
        rec_volt: np.ndarray | None = None

        try:
            if config.recording_mode == RecordingMode.PACED:
                rec = load_paced_recording(fp, cond, config)
                rec_time_ms, rec_volt = rec.time_ms, rec.sweeps_mv
                res = analyze_paced_recording(rec, config)
            else:
                rec = load_spontaneous_recording(fp, cond, config)
                rec_time_ms, rec_volt = rec.time_ms, rec.voltage_mv
                res = analyze_spontaneous_recording(rec, config)

            # Export per-file CSVs
            _export_recording_tables(res, analyses_dir / cond, config)

            # Diagnostic plots
            plot_rel: dict[str, str] = {}
            if config.generate_plots:
                paths = generate_recording_plots(res, img_dir / cond, config)
                plot_rel = {k: str(p.relative_to(run_dir)) for k, p in paths.items()}

            entry: dict[str, Any] = {
                "id": rec_id,
                "condition": cond,
                "filename": fp.name,
                "filepath": str(fp),
                "status": res.qc_status,
                "excluded": False,
                "note": "",
                "warnings": res.qc_warnings,
                "error": "",
                "sampling_rate_hz": round(res.sampling_rate_hz, 1),
                "n_beats": res.n_total_beats,
                "ss_sweeps": res.ss_sweeps,
                "bvr_sweeps": res.bvr_sweeps,
                "stim_source": res.stim_source,
                "stim_end_ms": round(res.stim_end_ms, 2) if res.stim_end_ms is not None else None,
                "summary": {
                    k: (None if isinstance(v, float) and not np.isfinite(v) else v)
                    for k, v in res.summary.items()
                },
                "plots": plot_rel,
            }
            qc_records.append(entry)
            if progress_cb is not None:
                progress_cb(idx, total, f"Finished {rec_id}", entry)

        except Exception as exc:
            err_msg = str(exc)
            logger.warning("Failed to analyze %s: %s", rec_id, err_msg)
            plot_rel = {}
            if config.generate_plots:
                err_img = plot_error_trace(
                    fp,
                    err_msg,
                    error_dir / cond / f"{fp.stem}_ERROR.png",
                    time_ms=rec_time_ms,
                    voltage_mv=rec_volt,
                    threshold_mv=config.min_peak_height_mv if config.recording_mode == RecordingMode.SPONTANEOUS else None,
                )
                plot_rel["error"] = str(err_img.relative_to(run_dir))

            error_rows.append({
                "Time": datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
                "Condition": cond,
                "File": fp.name,
                "Error": err_msg,
            })
            entry = {
                "id": rec_id,
                "condition": cond,
                "filename": fp.name,
                "filepath": str(fp),
                "status": "failed",
                "excluded": False,
                "note": "",
                "warnings": [],
                "error": err_msg,
                "summary": {},
                "plots": plot_rel,
            }
            qc_records.append(entry)
            if progress_cb is not None:
                progress_cb(idx, total, f"Failed {rec_id}: {err_msg}", entry)

    if error_rows:
        error_dir.mkdir(parents=True, exist_ok=True)
        pd.DataFrame(error_rows).to_csv(error_dir / "error.csv", index=False)

    # Write combined tables
    df_wide = _write_combined_tables(run_dir, qc_records, config)

    # Summary LS-theme plots
    summary_plots: dict[str, Any] = {}
    if config.generate_plots and not df_wide.empty:
        raw_plots = generate_summary_plots(df_wide, run_dir / "plots", config.recording_mode)
        summary_plots = {
            k: {
                "png": str(v["png"].relative_to(run_dir)),
                "pdf": str(v["pdf"].relative_to(run_dir)),
                "title": v["title"],
            }
            for k, v in raw_plots.items()
        }

    elapsed_sec = round(time.monotonic() - t0, 2)
    finished_at = datetime.now().strftime("%Y-%m-%d %H:%M:%S")
    cli_cmd = " ".join(shlex.quote(a) for a in config.to_cli_args())

    run_info = {
        "version": __version__,
        "run_name": run_dir.name,
        "run_dir": str(run_dir),
        "started_at": started_at,
        "finished_at": finished_at,
        "elapsed_sec": elapsed_sec,
        "cancelled": cancelled,
        "n_total": total,
        "n_processed": len(qc_records),
        "n_good": sum(1 for r in qc_records if r["status"] == "good"),
        "n_review": sum(1 for r in qc_records if r["status"] == "review"),
        "n_failed": sum(1 for r in qc_records if r["status"] == "failed"),
        "cli_command": cli_cmd,
        "config": config.to_dict(),
    }
    (run_dir / "run_info.json").write_text(json.dumps(run_info, indent=2), encoding="utf-8")

    qc_state = {
        "run_name": run_dir.name,
        "updated_at": finished_at,
        "recordings": qc_records,
        "summary_plots": summary_plots,
    }
    (run_dir / "qc_state.json").write_text(json.dumps(qc_state, indent=2), encoding="utf-8")

    if config.generate_report:
        build_html_report(run_dir)
        build_pdf_report(run_dir)

    return {"run_info": run_info, "qc_state": qc_state}
