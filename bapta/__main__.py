"""Command-line interface for BAPTA v2.0.

Usage:
    python -m bapta ui [--port 8766] [--no-browser]
    python -m bapta preflight --data demo_data/paced --mode paced
    python -m bapta analyze --data demo_data/paced --output results/demo_paced --mode paced
    python -m bapta rebuild results/demo_paced
"""

from __future__ import annotations

import argparse
import json
import logging
import sys
from datetime import datetime
from pathlib import Path

from . import __version__
from .config import AnalysisConfig, DEFAULT_APD_VALUES, FileFormat, RecordingMode, SaveMode
from .preflight import run_preflight


def _parse_apds(raw: str) -> tuple[int, ...]:
    vals = []
    for part in raw.replace(";", ",").split(","):
        part = part.strip()
        if part:
            vals.append(int(part))
    return tuple(vals) if vals else DEFAULT_APD_VALUES


def _add_analysis_args(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--data", required=True, help="Root folder containing condition subfolders (or recordings)")
    parser.add_argument("--output", default=None, help="Output run directory (default: results/run_<timestamp>)")
    parser.add_argument("--mode", choices=["paced", "spontaneous"], default="paced", help="Recording mode")
    parser.add_argument(
        "--format", dest="file_format", choices=["auto", ".abf", ".csv", ".txt", "abf", "csv", "txt"],
        default="auto", help="Recording file format",
    )
    parser.add_argument(
        "--apds", default=",".join(str(v) for v in DEFAULT_APD_VALUES),
        help="Comma-separated APD percentages (APD90 always included)",
    )
    parser.add_argument("--sweeps", type=int, default=5, help="Steady-state sweeps/beats to average (default: 5)")
    parser.add_argument("--sweeps-sd", type=int, default=30, help="Beats/pairs for SD1/SD2 BVR (default: 30)")
    parser.add_argument("--save-mode", choices=["SS", "All"], default="SS", help="Save steady-state or all beats (spontaneous)")
    parser.add_argument("--time-unit", choices=["s", "ms"], default="s", help="Time unit for CSV/TXT inputs")
    parser.add_argument("--channel", type=int, default=0, help="ABF channel index (default: 0)")
    parser.add_argument("--stim-end-ms", type=float, default=None, help="Manual stimulus artifact end time (ms, paced)")
    parser.add_argument("--ediast-quantile", type=float, default=0.55, help="Ediast polarization quantile (default: 0.55)")
    parser.add_argument("--dvdt-filter", choices=["none", "savgol"], default="none", help="Optional derivative filter")
    parser.add_argument("--min-peak-height", type=float, default=-10.0, help="Minimum peak voltage in mV (spontaneous)")
    parser.add_argument("--min-prominence", type=float, default=20.0, help="Minimum peak prominence in mV (spontaneous)")
    parser.add_argument("--min-peak-distance", type=float, default=100.0, help="Minimum cycle length in ms (spontaneous)")
    parser.add_argument("--no-representatives", action="store_true", help="Skip representative trace CSV export")
    parser.add_argument("--no-plots", action="store_true", help="Skip generating PNG/PDF plots")
    parser.add_argument("--no-report", action="store_true", help="Skip generating HTML and PDF reports")


def _config_from_ns(ns: argparse.Namespace) -> AnalysisConfig:
    out_dir = Path(ns.output) if ns.output else Path("results") / f"run_{datetime.now().strftime('%Y-%m-%d_%H%M%S')}"
    return AnalysisConfig(
        data_path=Path(ns.data),
        output_path=out_dir,
        recording_mode=RecordingMode(ns.mode),
        file_format=FileFormat(ns.file_format if ns.file_format in ("auto", ".abf", ".csv", ".txt") else "." + ns.file_format),
        apd_values=_parse_apds(ns.apds),
        sweeps=ns.sweeps,
        sweeps_sd=ns.sweeps_sd,
        save_mode=SaveMode(ns.save_mode),
        save_representatives=not ns.no_representatives,
        time_unit=ns.time_unit,
        channel=ns.channel,
        stim_end_ms=ns.stim_end_ms,
        ediast_quantile=ns.ediast_quantile,
        dvdt_filter=ns.dvdt_filter,
        min_peak_height_mv=ns.min_peak_height,
        min_prominence_mv=ns.min_prominence,
        min_peak_distance_ms=ns.min_peak_distance,
        generate_plots=not ns.no_plots,
        generate_report=not ns.no_report,
    )


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(prog="bapta", description="BAPTA — Batch Action Potential Analyzer")
    parser.add_argument("--version", action="version", version=f"BAPTA {__version__}")
    sub = parser.add_subparsers(dest="command")

    # analyze
    p_an = sub.add_parser("analyze", help="Run batch AP analysis on a data directory")
    _add_analysis_args(p_an)
    p_an.add_argument("--skip-preflight", action="store_true", help="Run without pre-flight summary")

    # preflight
    p_pf = sub.add_parser("preflight", help="Inspect recordings before analysis")
    _add_analysis_args(p_pf)
    p_pf.add_argument("--json", dest="as_json", action="store_true", help="Print JSON report")

    # rebuild / report
    p_rb = sub.add_parser("rebuild", help="Rebuild combined tables, plots and reports from a finished run folder")
    p_rb.add_argument("run_dir", help="Path to an existing BAPTA run folder")

    p_rp = sub.add_parser("report", help="Regenerate HTML and PDF reports for a finished run folder")
    p_rp.add_argument("run_dir", help="Path to an existing BAPTA run folder")

    # ui
    p_ui = sub.add_parser("ui", help="Launch the local BAPTA web app")
    p_ui.add_argument("--port", type=int, default=8766, help="Local TCP port (default: 8766)")
    p_ui.add_argument("--no-browser", action="store_true", help="Do not open a browser tab automatically")

    args = parser.parse_args(argv)
    logging.basicConfig(level=logging.INFO, format="%(asctime)s %(levelname)-7s %(message)s", datefmt="%H:%M:%S")
    for noisy in ("fontTools", "matplotlib", "PIL"):
        logging.getLogger(noisy).setLevel(logging.WARNING)

    if args.command is None or args.command == "ui":
        from .web import run_server
        port = getattr(args, "port", 8766)
        no_browser = getattr(args, "no_browser", False)
        run_server(port=port, open_browser=not no_browser)
        return 0

    if args.command == "preflight":
        cfg = _config_from_ns(args)
        rep = run_preflight(cfg)
        if args.as_json:
            print(json.dumps(rep.to_dict(), indent=2))
        else:
            print(f"Pre-flight ({rep.recording_mode}): {rep.n_ok} OK, {rep.n_check} check, {rep.n_failed} failed")
            for w in rep.global_warnings:
                print(f"  [WARNING] {w}")
            for it in rep.items:
                rate = f"{it.sampling_rate_hz:.0f} Hz" if it.sampling_rate_hz else "?"
                sw = f"{it.n_sweeps} sweeps" if it.n_sweeps is not None else "?"
                note = f" — {'; '.join(it.issues)}" if it.issues else ""
                print(f"  [{it.status.upper():6s}] {it.condition}/{it.filename} ({rate}, {sw}){note}")
        return 0 if rep.can_start else 1

    if args.command == "analyze":
        from .pipeline import run_batch_analysis
        cfg = _config_from_ns(args)
        if not args.skip_preflight:
            rep = run_preflight(cfg)
            print(f"Pre-flight: {rep.n_ok} OK · {rep.n_check} check · {rep.n_failed} failed")
            for w in rep.global_warnings:
                print(f"  Warning: {w}")
            if not rep.can_start:
                print("No runnable recordings found.", file=sys.stderr)
                return 1

        def _prog(done: int, total: int, msg: str, _entry):
            if done > 0:
                print(f"[{done}/{total}] {msg}")

        out = run_batch_analysis(cfg, progress_cb=_prog)
        info = out["run_info"]
        print(
            f"Done in {info['elapsed_sec']:.1f} s: {info['n_good']} good, "
            f"{info['n_review']} to review, {info['n_failed']} failed -> {info['run_dir']}"
        )
        return 0

    if args.command == "rebuild":
        from .pipeline import rebuild_run_outputs
        rd = Path(args.run_dir)
        rebuild_run_outputs(rd)
        print(f"Rebuilt tables, plots, and reports in {rd}")
        return 0

    if args.command == "report":
        from .report import build_html_report, build_pdf_report
        rd = Path(args.run_dir)
        build_html_report(rd)
        build_pdf_report(rd)
        print(f"Built HTML and PDF reports in {rd}")
        return 0

    return 1


if __name__ == "__main__":
    raise SystemExit(main())
