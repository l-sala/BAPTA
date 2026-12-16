"""Reproducible A4 PDF and standalone HTML run reports for BAPTA v2.0.

Follows the lab report standard from CultureMeter (`report.py`) and DESIGN_GUIDELINES.md §9:
  - A4 portrait, 0.6 in margins, white page, light theme only
  - Ink #111827, muted #6b7280, rules #d1d5db, 0.6 pt hairlines
  - Title & subtitle -> KPI summary -> per-condition stats -> warnings & QC exclusions
    -> LS-theme summary plots -> per-recording table -> reproducible settings & versions
    -> QC diagnostic image grid (2x2 per page, JPEG compressed to keep file size compact).
"""

from __future__ import annotations

import html
import io
import json
import platform
import textwrap
from datetime import datetime
from pathlib import Path
from typing import Any

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.backends.backend_pdf import PdfPages
import numpy as np
import pandas as pd
from PIL import Image

A4 = (8.27, 11.69)  # inches
MARGIN = 0.6
INK = "#111827"
MUTED = "#6b7280"
RULE = "#d1d5db"
QC_DPI = 150
QC_QUALITY = 82


class _PdfDoc:
    """Simple A4 layout helper modeled directly on CultureMeter's Doc."""

    W, H = A4

    def __init__(self, pdf: PdfPages, header: str) -> None:
        self.pdf = pdf
        self.header = header
        self.fig: plt.Figure | None = None
        self.y = 0.0
        self.pages: list[plt.Figure] = []

    def new_page(self) -> None:
        self.fig = plt.figure(figsize=A4, layout="none")
        self.pages.append(self.fig)
        self.text(MARGIN, 0.30, self.header, size=7.5, color=MUTED)
        self.rule(0.48)
        self.y = 0.72

    def need(self, height: float) -> None:
        if self.fig is None or self.y + height > self.H - MARGIN - 0.25:
            self.new_page()

    def text(
        self,
        x: float,
        y: float,
        s: str,
        size: float = 9.0,
        weight: str = "normal",
        color: str = INK,
        ha: str = "left",
        mono: bool = False,
    ) -> None:
        assert self.fig is not None
        self.fig.text(
            x / self.W,
            1.0 - y / self.H,
            s,
            fontsize=size,
            fontweight=weight,
            color=color,
            ha=ha,
            va="top",
            family="monospace" if mono else "sans-serif",
        )

    def rule(self, y: float, color: str = RULE) -> None:
        assert self.fig is not None
        self.fig.add_artist(
            plt.Line2D(
                [MARGIN / self.W, 1.0 - MARGIN / self.W],
                [1.0 - y / self.H] * 2,
                color=color,
                linewidth=0.6,
            )
        )

    def title(self, s: str, sub: str | None = None) -> None:
        self.need(0.9)
        self.text(MARGIN, self.y, s, size=17, weight="bold")
        self.y += 0.36
        if sub:
            self.text(MARGIN, self.y, sub, size=9.2, color=MUTED)
            self.y += 0.24
        self.y += 0.08

    def heading(self, s: str) -> None:
        self.need(0.55)
        self.y += 0.10
        self.text(MARGIN, self.y, s, size=11.5, weight="bold")
        self.y += 0.22
        self.rule(self.y)
        self.y += 0.14

    def para(self, s: str, size: float = 8.8, color: str = INK, mono: bool = False, indent: float = 0.0) -> None:
        width = max(25, int((self.W - 2 * MARGIN - indent) * 72 / (size * (0.62 if mono else 0.50))))
        for line in (textwrap.wrap(str(s), width, subsequent_indent="  " if mono else "") or [""]):
            self.need(size / 72 * 1.48)
            self.text(MARGIN + indent, self.y, line, size=size, color=color, mono=mono)
            self.y += size / 72 * 1.48

    def bullets(self, items: list[str], size: float = 8.5) -> None:
        for item in items:
            self.need(0.20)
            self.text(MARGIN + 0.04, self.y, "•", size=size)
            self.para(item, size=size, indent=0.18)

    def stats(self, items: list[tuple[str, str]]) -> None:
        self.need(0.72)
        width = (self.W - 2 * MARGIN) / max(4, len(items))
        for i, (label, value) in enumerate(items):
            self.text(MARGIN + i * width, self.y, label, size=7.8, color=MUTED)
            self.text(MARGIN + i * width, self.y + 0.17, value, size=15.0, weight="bold")
        self.y += 0.64

    def table(self, rows: list[dict[str, Any]], cols: list[tuple[str, str, float, str]], size: float = 7.2) -> None:
        row_h = size / 72 * 1.68

        def header() -> None:
            x = MARGIN
            for label, _, w, align in cols:
                self.text(
                    x + (w - 0.04 if align == "r" else 0.0),
                    self.y,
                    label,
                    size=size,
                    weight="bold",
                    ha="right" if align == "r" else "left",
                )
                x += w
            self.y += row_h
            self.rule(self.y - row_h * 0.25)

        self.need(row_h * 3)
        header()
        for row in rows:
            if self.y + row_h > self.H - MARGIN - 0.30:
                self.new_page()
                header()
            x = MARGIN
            for _, key, w, align in cols:
                val = str(row.get(key, ""))
                max_chars = max(3, int(w * 72 / (size * 0.56)))
                if len(val) > max_chars:
                    val = val[: max_chars - 1] + "…"
                self.text(
                    x + (w - 0.04 if align == "r" else 0.0),
                    self.y,
                    val,
                    size=size,
                    ha="right" if align == "r" else "left",
                )
                x += w
            self.y += row_h
        self.y += 0.12

    def add_image_page(self, heading_text: str, img_path: Path, caption: str = "") -> None:
        self.new_page()
        self.heading(heading_text)
        im = Image.open(img_path).convert("RGB")
        buf = io.BytesIO()
        im.save(buf, format="JPEG", quality=90)
        buf.seek(0)
        arr = np.asarray(Image.open(buf))
        iw, ih = im.size
        avail_w = self.W - 2 * MARGIN
        avail_h = self.H - self.y - MARGIN - 0.55
        scale = min(avail_w / iw, avail_h / ih)
        pw = iw * scale
        ph = ih * scale
        left = (self.W - pw) / 2.0
        bottom = self.H - self.y - ph
        assert self.fig is not None
        ax = self.fig.add_axes([left / self.W, bottom / self.H, pw / self.W, ph / self.H])
        ax.imshow(arr)
        ax.axis("off")
        if caption:
            self.text(MARGIN, self.y + ph + 0.12, caption, size=8.0, color=MUTED)

    def add_qc_grid(self, entries: list[tuple[str, Path]]) -> None:
        """Place 4 QC figures per A4 page (2x2) with crisp filename captions."""
        if not entries:
            return
        per_page = 4
        for start in range(0, len(entries), per_page):
            chunk = entries[start : start + per_page]
            self.new_page()
            self.heading(f"Quality control traces ({start + 1}–{start + len(chunk)} of {len(entries)})")
            gap_x, gap_y = 0.22, 0.34
            cell_w = (self.W - 2 * MARGIN - gap_x) / 2.0
            cell_h = (self.H - self.y - MARGIN - 0.35 - gap_y) / 2.0
            for idx, (label, img_path) in enumerate(chunk):
                if not img_path.exists():
                    continue
                r, c = divmod(idx, 2)
                x0 = MARGIN + c * (cell_w + gap_x)
                y0 = self.y + r * (cell_h + gap_y)
                im = Image.open(img_path).convert("RGB")
                im.thumbnail((1100, 800), Image.Resampling.LANCZOS)
                buf = io.BytesIO()
                im.save(buf, format="JPEG", quality=QC_QUALITY)
                buf.seek(0)
                arr = np.asarray(Image.open(buf))
                iw, ih = im.size
                img_h_max = cell_h - 0.24
                scale = min(cell_w / iw, img_h_max / ih)
                pw, ph = iw * scale, ih * scale
                left = x0 + (cell_w - pw) / 2.0
                bottom = self.H - (y0 + ph)
                assert self.fig is not None
                ax = self.fig.add_axes([left / self.W, bottom / self.H, pw / self.W, ph / self.H])
                ax.imshow(arr)
                ax.axis("off")
                self.text(x0, y0 + ph + 0.05, label[:58], size=7.2, color=MUTED)

    def finish(self) -> None:
        total = len(self.pages)
        for i, fig in enumerate(self.pages, start=1):
            fig.text(
                (self.W - MARGIN) / self.W,
                0.30 / self.H,
                f"Page {i} of {total}",
                fontsize=7.5,
                color=MUTED,
                ha="right",
                va="bottom",
            )
            self.pdf.savefig(fig, dpi=QC_DPI)
            plt.close(fig)
        self.pages.clear()


def _fmt(v: Any, digits: int = 1) -> str:
    try:
        f = float(v)
        if np.isnan(f):
            return "—"
        return f"{f:.{digits}f}"
    except Exception:
        return "—"


def _condition_summary_rows(df: pd.DataFrame, mode: str) -> list[dict[str, str]]:
    if df.empty or "Folder" not in df.columns:
        return []
    baseline_col = "Ediast (mV)" if mode == "paced" else "MDP (mV)"
    rows: list[dict[str, str]] = []
    for cond, grp in df.groupby("Folder", sort=False):
        def ms(col: str, d: int = 1) -> str:
            if col not in grp.columns:
                return "—"
            vals = pd.to_numeric(grp[col], errors="coerce").dropna().to_numpy(dtype=float)
            if len(vals) == 0:
                return "—"
            if len(vals) == 1:
                return f"{vals[0]:.{d}f}"
            sem = float(np.std(vals, ddof=1) / np.sqrt(len(vals)))
            return f"{np.mean(vals):.{d}f} ± {sem:.{d}f}"

        row = {
            "Condition": str(cond),
            "n": str(len(grp)),
            "Baseline": ms(baseline_col, 1),
            "APA": ms("APA (mV)", 1),
            "dVdt": ms("dV/dt max (V/s)", 1),
            "APD90": ms("APD 90 (ms)", 1),
            "Tri": ms("Triangulation (ms)", 1),
            "SD1": ms("SD1 (ms)", 2),
            "SD2": ms("SD2 (ms)", 2),
            "Freq": ms("Frequency (Hz)", 2) if mode == "spontaneous" else "—",
        }
        rows.append(row)
    return rows


def _safe_read_csv(path: Path) -> pd.DataFrame:
    if not path.exists() or path.stat().st_size == 0:
        return pd.DataFrame()
    try:
        return pd.read_csv(path)
    except pd.errors.EmptyDataError:
        return pd.DataFrame()


def build_pdf_report(run_dir: Path) -> Path:
    """Build (or rebuild) report.pdf from a finished BAPTA run folder."""
    run_info_path = run_dir / "run_info.json"
    qc_path = run_dir / "qc_state.json"
    wide_csv = run_dir / "analyses" / "Combined Mean Values_wide.csv"

    run_info = json.loads(run_info_path.read_text(encoding="utf-8")) if run_info_path.exists() else {}
    qc_state = json.loads(qc_path.read_text(encoding="utf-8")) if qc_path.exists() else {"recordings": []}
    df_wide = _safe_read_csv(wide_csv)

    mode = run_info.get("config", {}).get("recording_mode", "paced")
    mode_label = "Paced (triggered)" if mode == "paced" else "Spontaneous (gap-free)"
    timestamp = run_info.get("finished_at") or datetime.now().strftime("%Y-%m-%d %H:%M")
    header = f"BAPTA v{run_info.get('version', '2.0.0')} · {mode_label} · {timestamp}"

    recs = qc_state.get("recordings", [])
    n_total = len(recs)
    n_good = sum(1 for r in recs if r.get("status") == "good" and not r.get("excluded"))
    n_review = sum(1 for r in recs if r.get("status") == "review" and not r.get("excluded"))
    n_excluded = sum(1 for r in recs if r.get("excluded"))
    n_failed = sum(1 for r in recs if r.get("status") == "failed")

    out_pdf = run_dir / "report.pdf"
    with PdfPages(out_pdf) as pdf:
        doc = _PdfDoc(pdf, header)
        doc.new_page()
        doc.title(
            "BAPTA Action Potential Analysis Report",
            f"{mode_label} · Data: {run_info.get('config', {}).get('data_path', '')}",
        )
        doc.stats([
            ("Recordings", str(n_total)),
            ("Included (good)", str(n_good)),
            ("To review", str(n_review)),
            ("Excluded / failed", f"{n_excluded} / {n_failed}"),
        ])

        # Per-condition summary table
        cond_rows = _condition_summary_rows(df_wide, mode)
        if cond_rows:
            doc.heading("Condition summary (mean ± SEM, active recordings)")
            base_hdr = "Ediast (mV)" if mode == "paced" else "MDP (mV)"
            cols = [
                ("Condition", "Condition", 1.55, "l"),
                ("n", "n", 0.30, "r"),
                (base_hdr, "Baseline", 0.85, "r"),
                ("APA (mV)", "APA", 0.80, "r"),
                ("dV/dt (V/s)", "dVdt", 0.85, "r"),
                ("APD90 (ms)", "APD90", 0.85, "r"),
                ("Tri (ms)", "Tri", 0.72, "r"),
                ("SD1 (ms)", "SD1", 0.58, "r"),
                ("SD2 (ms)", "SD2", 0.57, "r"),
            ]
            doc.table(cond_rows, cols, size=7.0)

        # Warnings & manual exclusions
        warn_lines = []
        for r in recs:
            if r.get("excluded"):
                note = f" ({r['note']})" if r.get("note") else ""
                warn_lines.append(f"Excluded: {r['condition']}/{r['filename']}{note}")
            elif r.get("status") == "failed":
                warn_lines.append(f"Failed: {r['condition']}/{r['filename']} — {r.get('error', 'analysis error')}")
            elif r.get("warnings"):
                warn_lines.append(f"Review: {r['condition']}/{r['filename']} — {'; '.join(r['warnings'])}")
        if warn_lines:
            doc.heading("Quality control notes & exclusions")
            doc.bullets(warn_lines[:40], size=8.0)

        # Summary LS-theme plot
        ov_png = run_dir / "plots" / "summary_overview.png"
        if ov_png.exists():
            doc.add_image_page(
                "Summary plots (LS theme)",
                ov_png,
                "Individual cell means (points), condition mean (crossbar), and SEM (black error bars).",
            )

        # Per-recording table
        if recs:
            doc.new_page()
            doc.heading("Per-recording results")
            base_key = "Ediast (mV)" if mode == "paced" else "MDP (mV)"
            per_rows = []
            for r in recs:
                sm = r.get("summary") or {}
                st = "Excluded" if r.get("excluded") else str(r.get("status", "")).capitalize()
                per_rows.append({
                    "File": f"{r['condition']}/{Path(r['filename']).stem}",
                    "Status": st,
                    "Base": _fmt(sm.get(base_key), 1),
                    "APA": _fmt(sm.get("APA (mV)"), 1),
                    "dVdt": _fmt(sm.get("dV/dt max (V/s)"), 1),
                    "APD90": _fmt(sm.get("APD 90 (ms)"), 1),
                    "Tri": _fmt(sm.get("Triangulation (ms)"), 1),
                    "SD1": _fmt(sm.get("SD1 (ms)"), 2),
                    "SD2": _fmt(sm.get("SD2 (ms)"), 2),
                })
            cols_rec = [
                ("Recording", "File", 2.15, "l"),
                ("Status", "Status", 0.68, "l"),
                ("Base", "Base", 0.62, "r"),
                ("APA", "APA", 0.60, "r"),
                ("dV/dt", "dVdt", 0.68, "r"),
                ("APD90", "APD90", 0.68, "r"),
                ("Tri", "Tri", 0.58, "r"),
                ("SD1", "SD1", 0.54, "r"),
                ("SD2", "SD2", 0.54, "r"),
            ]
            doc.table(per_rows, cols_rec, size=7.0)

        # Reproducibility page
        doc.heading("Run settings & reproducibility")
        cfg = run_info.get("config", {})
        doc.para(f"BAPTA version: {run_info.get('version', '2.0.0')}  |  Python {platform.python_version()} ({platform.system()})")
        doc.para(f"Elapsed time: {run_info.get('elapsed_sec', 0):.1f} s  |  Mode: {mode_label}")
        doc.para(
            f"APDs: {cfg.get('apd_values')}  |  Steady-state sweeps: {cfg.get('sweeps')}  |  "
            f"BVR sweeps: {cfg.get('sweeps_sd')}  |  dV/dt filter: {cfg.get('dvdt_filter', 'none')}"
        )
        if run_info.get("cli_command"):
            doc.para("Equivalent CLI command:", size=8.5, color=MUTED)
            doc.para(run_info["cli_command"], size=7.6, mono=True)

        # QC images grid
        qc_imgs: list[tuple[str, Path]] = []
        primary_plot_key = "ap_parameters" if mode == "paced" else "gap_free"
        for r in recs:
            plots = r.get("plots") or {}
            rel = plots.get(primary_plot_key) or plots.get("error")
            if rel:
                p = run_dir / rel
                if p.exists():
                    tag = " [EXCLUDED]" if r.get("excluded") else (" [REVIEW]" if r.get("status") == "review" else "")
                    qc_imgs.append((f"{r['condition']}/{r['filename']}{tag}", p))
        doc.add_qc_grid(qc_imgs)

        doc.finish()

    return out_pdf


def build_html_report(run_dir: Path) -> Path:
    """Build a standalone light-theme HTML run report following DESIGN_GUIDELINES.md."""
    run_info_path = run_dir / "run_info.json"
    qc_path = run_dir / "qc_state.json"
    wide_csv = run_dir / "analyses" / "Combined Mean Values_wide.csv"

    run_info = json.loads(run_info_path.read_text(encoding="utf-8")) if run_info_path.exists() else {}
    qc_state = json.loads(qc_path.read_text(encoding="utf-8")) if qc_path.exists() else {"recordings": []}
    df_wide = _safe_read_csv(wide_csv)

    mode = run_info.get("config", {}).get("recording_mode", "paced")
    mode_label = "Paced (triggered)" if mode == "paced" else "Spontaneous (gap-free)"
    recs = qc_state.get("recordings", [])
    n_total = len(recs)
    n_good = sum(1 for r in recs if r.get("status") == "good" and not r.get("excluded"))
    n_review = sum(1 for r in recs if r.get("status") == "review" and not r.get("excluded"))
    n_excluded = sum(1 for r in recs if r.get("excluded"))
    n_failed = sum(1 for r in recs if r.get("status") == "failed")

    cond_rows = _condition_summary_rows(df_wide, mode)
    base_col = "Ediast (mV)" if mode == "paced" else "MDP (mV)"

    cond_trs = "".join(
        f"<tr><td class='name'>{html.escape(r['Condition'])}</td><td class='num'>{r['n']}</td>"
        f"<td class='num'>{r['Baseline']}</td><td class='num'>{r['APA']}</td><td class='num'>{r['dVdt']}</td>"
        f"<td class='num'>{r['APD90']}</td><td class='num'>{r['Tri']}</td>"
        f"<td class='num'>{r['SD1']}</td><td class='num'>{r['SD2']}</td></tr>"
        for r in cond_rows
    )

    rec_trs = []
    for r in recs:
        sm = r.get("summary") or {}
        if r.get("excluded"):
            badge = "<span class='badge tone-neutral'>Excluded</span>"
        elif r.get("status") == "failed":
            badge = "<span class='badge tone-danger'>Failed</span>"
        elif r.get("status") == "review":
            badge = "<span class='badge tone-warning'>Review</span>"
        else:
            badge = "<span class='badge tone-info'>Good</span>"
        warns = "; ".join(r.get("warnings") or []) or r.get("error") or ""
        rec_trs.append(
            f"<tr><td class='name'>{html.escape(r['condition'])}/{html.escape(r['filename'])}</td>"
            f"<td>{badge}</td>"
            f"<td class='num'>{_fmt(sm.get(base_col), 1)}</td>"
            f"<td class='num'>{_fmt(sm.get('APA (mV)'), 1)}</td>"
            f"<td class='num'>{_fmt(sm.get('dV/dt max (V/s)'), 1)}</td>"
            f"<td class='num'>{_fmt(sm.get('APD 90 (ms)'), 1)}</td>"
            f"<td class='num'>{_fmt(sm.get('Triangulation (ms)'), 1)}</td>"
            f"<td class='num'>{_fmt(sm.get('SD1 (ms)'), 2)}</td>"
            f"<td class='num'>{_fmt(sm.get('SD2 (ms)'), 2)}</td>"
            f"<td class='meta'>{html.escape(warns)}</td></tr>"
        )

    ov_rel = "plots/summary_overview.png"
    ov_html = (
        f"<section class='section'><h2>Condition summary plot</h2>"
        f"<div class='card card-body'><img class='plot-img' src='{ov_rel}' alt='Summary overview'></div></section>"
        if (run_dir / ov_rel).exists() else ""
    )

    primary_key = "ap_parameters" if mode == "paced" else "gap_free"
    qc_cards = []
    for r in recs:
        plots = r.get("plots") or {}
        rel = plots.get(primary_key) or plots.get("error")
        if rel and (run_dir / rel).exists():
            qc_cards.append(
                f"<div class='card card-body'><div class='qc-title'>{html.escape(r['condition'])} / {html.escape(r['filename'])}</div>"
                f"<img class='plot-img' src='{html.escape(rel)}' alt='{html.escape(r['filename'])}'></div>"
            )

    page = f"""<!doctype html>
<html lang="en">
<head>
  <meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1">
  <title>BAPTA Run Report</title>
  <style>
    * {{ box-sizing: border-box; }}
    body {{ margin: 0; font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif; font-size: 14px; line-height: 20px; background: #f9fafb; color: #111827; }}
    main {{ max-width: 1200px; margin: 0 auto; padding: 24px; }}
    h1 {{ margin: 0; font-size: 20px; line-height: 28px; }}
    h2 {{ margin: 0 0 8px; font-size: 14px; font-weight: 600; color: #374151; }}
    .intro {{ color: #6b7280; margin-top: 2px; }}
    .section {{ margin-top: 24px; }}
    .stats {{ display: grid; grid-template-columns: repeat(auto-fit, minmax(180px, 1fr)); gap: 16px; margin-top: 16px; }}
    .card {{ background: #ffffff; border: 1px solid #e5e7eb; border-radius: 8px; }}
    .card-body {{ padding: 16px; }}
    .stat-label {{ font-size: 12px; color: #6b7280; }}
    .stat-val {{ font-size: 20px; font-weight: 600; font-variant-numeric: tabular-nums; margin-top: 2px; }}
    .table-wrap {{ overflow-x: auto; }}
    table {{ width: 100%; border-collapse: collapse; }}
    th {{ padding: 10px 14px; text-align: left; font-weight: 500; color: #4b5563; background: #f9fafb; border-bottom: 1px solid #e5e7eb; white-space: nowrap; }}
    td {{ padding: 9px 14px; color: #4b5563; border-top: 1px solid #f3f4f6; }}
    td.name {{ font-weight: 500; color: #111827; }}
    th.num, td.num {{ text-align: right; font-variant-numeric: tabular-nums; white-space: nowrap; }}
    td.meta {{ font-size: 12px; color: #6b7280; }}
    .badge {{ display: inline-block; padding: 2px 8px; border-radius: 4px; font-size: 12px; }}
    .tone-info {{ background: #dbeafe; color: #1d4ed8; }}
    .tone-warning {{ background: #fef3c7; color: #92400e; }}
    .tone-danger {{ background: #fee2e2; color: #b91c1c; }}
    .tone-neutral {{ background: #f3f4f6; color: #374151; }}
    .plot-img {{ display: block; width: 100%; height: auto; border-radius: 4px; }}
    .qc-grid {{ display: grid; grid-template-columns: repeat(auto-fill, minmax(460px, 1fr)); gap: 16px; }}
    .qc-title {{ font-size: 12px; font-weight: 600; color: #374151; margin-bottom: 8px; }}
    code {{ font-family: ui-monospace, SFMono-Regular, Menlo, monospace; font-size: 12.5px; color: #374151; }}
  </style>
</head>
<body>
  <main>
    <h1>BAPTA Run Report</h1>
    <p class="intro">{html.escape(mode_label)} · {html.escape(str(run_info.get('finished_at', '')))} · <code>{html.escape(str(run_info.get('config', {}).get('data_path', '')))}</code></p>
    <div class="stats">
      <div class="card card-body"><div class="stat-label">Recordings</div><div class="stat-val">{n_total}</div></div>
      <div class="card card-body"><div class="stat-label">Good</div><div class="stat-val">{n_good}</div></div>
      <div class="card card-body"><div class="stat-label">To review</div><div class="stat-val">{n_review}</div></div>
      <div class="card card-body"><div class="stat-label">Excluded / failed</div><div class="stat-val">{n_excluded} / {n_failed}</div></div>
    </div>
    {"" if not cond_trs else f'''
    <section class="section">
      <h2>Condition summary (mean ± SEM)</h2>
      <div class="card table-wrap">
        <table>
          <thead><tr><th>Condition</th><th class="num">n</th><th class="num">{base_col}</th><th class="num">APA (mV)</th><th class="num">dV/dt max (V/s)</th><th class="num">APD90 (ms)</th><th class="num">Triangulation (ms)</th><th class="num">SD1 (ms)</th><th class="num">SD2 (ms)</th></tr></thead>
          <tbody>{cond_trs}</tbody>
        </table>
      </div>
    </section>'''}
    {ov_html}
    <section class="section">
      <h2>Per-recording table</h2>
      <div class="card table-wrap">
        <table>
          <thead><tr><th>Recording</th><th>Status</th><th class="num">{base_col}</th><th class="num">APA</th><th class="num">dV/dt</th><th class="num">APD90</th><th class="num">Tri</th><th class="num">SD1</th><th class="num">SD2</th><th>Notes</th></tr></thead>
          <tbody>{"".join(rec_trs)}</tbody>
        </table>
      </div>
    </section>
    {"" if not qc_cards else f'''
    <section class="section">
      <h2>Quality control diagnostic traces</h2>
      <div class="qc-grid">{"".join(qc_cards)}</div>
    </section>'''}
    <section class="section">
      <h2>Reproducibility</h2>
      <div class="card card-body"><code>{html.escape(str(run_info.get("cli_command", "")))}</code></div>
    </section>
  </main>
</body>
</html>
"""
    out_html = run_dir / "run_report.html"
    out_html.write_text(page, encoding="utf-8")
    return out_html
