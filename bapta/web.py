#!/usr/bin/env python3
"""BAPTA local web application (aligned with CultureMeter, ECC, and AUTOMEA).

    python app.py                        # opens http://127.0.0.1:8766 in the browser
    python app.py --port 8766 --no-browser

Runs strictly locally on 127.0.0.1. Every run writes into its own timestamped folder
under results/run_<date>_<time> (or a chosen output folder), never modifying raw files.
"""

from __future__ import annotations

import argparse
import atexit
import json
import os
import shlex
import shutil
import threading
import time
import webbrowser
from datetime import datetime
from pathlib import Path
from typing import Any

os.environ.setdefault("MPLBACKEND", "Agg")

import numpy as np
import pandas as pd
from flask import Flask, jsonify, request, send_file, send_from_directory

from bapta import __version__
from bapta.config import AVAILABLE_APD_VALUES, AnalysisConfig, DEFAULT_APD_VALUES
from bapta.preflight import run_preflight
from ui import native_dialog

ROOT = Path(__file__).resolve().parent.parent
UI_DIR = ROOT / "ui"
RESULTS_DIR = ROOT / "results"
LOCAL_SETTINGS_PATH = ROOT / ".bapta_local.json"


def _load_local_settings() -> dict[str, Any]:
    if LOCAL_SETTINGS_PATH.exists():
        try:
            return json.loads(LOCAL_SETTINGS_PATH.read_text(encoding="utf-8"))
        except Exception:
            pass
    return {"recent_folders": []}


def _remember_folder(folder: str) -> None:
    if not folder:
        return
    data = _load_local_settings()
    recent = [p for p in data.get("recent_folders", []) if p != folder]
    recent.insert(0, folder)
    data["recent_folders"] = recent[:6]
    try:
        LOCAL_SETTINGS_PATH.write_text(json.dumps(data, indent=2), encoding="utf-8")
    except OSError:
        pass


class RunManager:
    """Tracks live background runs and reads finished runs from disk."""

    def __init__(self, results_dir: Path) -> None:
        self.results_dir = results_dir
        self.lock = threading.Lock()
        self.active: dict[str, dict[str, Any]] = {}  # run_name -> live state
        self.rebuild_lock = threading.Lock()

    def _safe_run_dir(self, run_name: str) -> Path | None:
        if not run_name or "/" in run_name or "\\" in run_name or ".." in run_name:
            return None
        d = (self.results_dir / run_name).resolve()
        try:
            d.relative_to(self.results_dir.resolve())
        except ValueError:
            return None
        return d

    def start_run(self, config: AnalysisConfig) -> str:
        self.results_dir.mkdir(parents=True, exist_ok=True)
        stamp = datetime.now().strftime("%Y-%m-%d_%H%M%S")
        base_name = f"run_{stamp}"
        run_name = base_name
        suffix = 1
        while (self.results_dir / run_name).exists() or run_name in self.active:
            suffix += 1
            run_name = f"{base_name}_{suffix}"

        run_dir = self.results_dir / run_name
        config.output_path = run_dir
        cancel_event = threading.Event()

        state: dict[str, Any] = {
            "run_name": run_name,
            "state": "running",
            "started_at": datetime.now().strftime("%Y-%m-%d %H:%M:%S"),
            "started_mono": time.monotonic(),
            "done": 0,
            "total": 0,
            "current": "Preparing recordings...",
            "eta_sec": None,
            "items": [],
            "error": None,
            "cancel_event": cancel_event,
            "config": config.to_dict(),
            "cli_command": " ".join(shlex.quote(a) for a in config.to_cli_args()),
        }

        with self.lock:
            self.active[run_name] = state

        _remember_folder(str(config.data_path))

        def _worker() -> None:
            def _progress(done: int, total: int, msg: str, entry: dict[str, Any] | None) -> None:
                with self.lock:
                    st = self.active.get(run_name)
                    if not st:
                        return
                    st["done"] = done
                    st["total"] = total
                    st["current"] = msg
                    elapsed = time.monotonic() - st["started_mono"]
                    if done > 0 and total > done:
                        st["eta_sec"] = round((elapsed / done) * (total - done), 1)
                    else:
                        st["eta_sec"] = 0.0
                    if entry is not None:
                        st["items"].append({
                            "id": entry["id"],
                            "condition": entry["condition"],
                            "filename": entry["filename"],
                            "status": entry["status"],
                            "warnings": entry.get("warnings", []),
                            "error": entry.get("error", ""),
                        })

            try:
                from bapta.pipeline import run_batch_analysis
                run_batch_analysis(config, progress_cb=_progress, cancel_event=cancel_event)
                with self.lock:
                    st = self.active.get(run_name)
                    if st:
                        st["state"] = "cancelled" if cancel_event.is_set() else "done"
                        st["current"] = "Cancelled" if cancel_event.is_set() else "Complete"
                        st["eta_sec"] = 0.0
            except Exception as exc:
                with self.lock:
                    st = self.active.get(run_name)
                    if st:
                        st["state"] = "failed"
                        st["error"] = str(exc)
                        st["current"] = f"Failed: {exc}"
            finally:
                # Keep finished entry briefly only if failed without files; otherwise disk owns it
                with self.lock:
                    st = self.active.get(run_name)
                    if st and st["state"] in ("done", "cancelled") and (run_dir / "run_info.json").exists():
                        del self.active[run_name]

        t = threading.Thread(target=_worker, name=f"bapta-{run_name}", daemon=True)
        t.start()
        return run_name

    def cancel_run(self, run_name: str) -> bool:
        with self.lock:
            st = self.active.get(run_name)
            if not st or st["state"] != "running":
                return False
            st["cancel_event"].set()
            st["current"] = "Stopping after current recording..."
            return True

    def active_runs(self) -> list[dict[str, Any]]:
        with self.lock:
            out = []
            for st in self.active.values():
                if st["state"] == "running":
                    out.append({
                        "run_name": st["run_name"],
                        "done": st["done"],
                        "total": st["total"],
                        "current": st["current"],
                        "mode": st["config"].get("recording_mode", "paced"),
                    })
            return out

    def list_runs(self) -> list[dict[str, Any]]:
        runs: list[dict[str, Any]] = []
        seen: set[str] = set()

        with self.lock:
            for name, st in self.active.items():
                seen.add(name)
                runs.append({
                    "run_name": name,
                    "state": st["state"],
                    "started_at": st["started_at"],
                    "elapsed_sec": round(time.monotonic() - st["started_mono"], 1),
                    "mode": st["config"].get("recording_mode", "paced"),
                    "data_path": st["config"].get("data_path", ""),
                    "n_total": st["total"],
                    "n_good": sum(1 for x in st["items"] if x["status"] == "good"),
                    "n_review": sum(1 for x in st["items"] if x["status"] == "review"),
                    "n_failed": sum(1 for x in st["items"] if x["status"] == "failed"),
                    "n_excluded": 0,
                })

        if self.results_dir.is_dir():
            for child in sorted(self.results_dir.iterdir(), reverse=True):
                if not child.is_dir() or child.name in seen:
                    continue
                info_p = child / "run_info.json"
                if not info_p.exists():
                    continue
                try:
                    info = json.loads(info_p.read_text(encoding="utf-8"))
                    qc_p = child / "qc_state.json"
                    qc = json.loads(qc_p.read_text(encoding="utf-8")) if qc_p.exists() else {"recordings": []}
                    recs = qc.get("recordings", [])
                    runs.append({
                        "run_name": child.name,
                        "state": "cancelled" if info.get("cancelled") else "done",
                        "started_at": info.get("started_at", ""),
                        "finished_at": info.get("finished_at", ""),
                        "elapsed_sec": info.get("elapsed_sec", 0),
                        "mode": info.get("config", {}).get("recording_mode", "paced"),
                        "data_path": info.get("config", {}).get("data_path", ""),
                        "n_total": info.get("n_total", len(recs)),
                        "n_good": sum(1 for r in recs if r.get("status") == "good" and not r.get("excluded")),
                        "n_review": sum(1 for r in recs if r.get("status") == "review" and not r.get("excluded")),
                        "n_excluded": sum(1 for r in recs if r.get("excluded")),
                        "n_failed": sum(1 for r in recs if r.get("status") == "failed"),
                        "has_pdf": (child / "report.pdf").exists(),
                        "has_html": (child / "run_report.html").exists(),
                    })
                except Exception:
                    continue
        return runs

    def get_run_detail(self, run_name: str) -> dict[str, Any] | None:
        with self.lock:
            st = self.active.get(run_name)
            if st is not None:
                return {
                    "run_name": st["run_name"],
                    "state": st["state"],
                    "started_at": st["started_at"],
                    "elapsed_sec": round(time.monotonic() - st["started_mono"], 1),
                    "done": st["done"],
                    "total": st["total"],
                    "current": st["current"],
                    "eta_sec": st["eta_sec"],
                    "items": list(st["items"]),
                    "error": st["error"],
                    "config": st["config"],
                    "cli_command": st["cli_command"],
                }

        run_dir = self._safe_run_dir(run_name)
        if run_dir is None or not (run_dir / "run_info.json").exists():
            return None

        info = json.loads((run_dir / "run_info.json").read_text(encoding="utf-8"))
        qc_p = run_dir / "qc_state.json"
        qc = json.loads(qc_p.read_text(encoding="utf-8")) if qc_p.exists() else {"recordings": [], "summary_plots": {}}
        wide_p = run_dir / "analyses" / "Combined Mean Values_wide.csv"
        cond_summary = _build_condition_summary(wide_p, info.get("config", {}).get("recording_mode", "paced"))

        return {
            "run_name": run_name,
            "state": "cancelled" if info.get("cancelled") else "done",
            "run_info": info,
            "qc_state": qc,
            "needs_rebuild": bool(qc.get("needs_rebuild", False)),
            "condition_summary": cond_summary,
            "has_pdf": (run_dir / "report.pdf").exists(),
            "has_html": (run_dir / "run_report.html").exists(),
            "has_wide_csv": wide_p.exists(),
            "has_long_csv": (run_dir / "analyses" / "Combined Mean Values.csv").exists(),
        }

    def update_qc(self, run_name: str, rec_id: str, excluded: bool | None = None, note: str | None = None) -> dict[str, Any] | None:
        run_dir = self._safe_run_dir(run_name)
        if run_dir is None:
            return None
        qc_p = run_dir / "qc_state.json"
        if not qc_p.exists():
            return None
        with self.rebuild_lock:
            qc = json.loads(qc_p.read_text(encoding="utf-8"))
            found = None
            for rec in qc.get("recordings", []):
                if rec.get("id") == rec_id:
                    if excluded is not None:
                        rec["excluded"] = bool(excluded)
                    if note is not None:
                        rec["note"] = str(note).strip()
                    found = rec
                    break
            if found is None:
                return None
            qc["needs_rebuild"] = True
            qc_p.write_text(json.dumps(qc, indent=2), encoding="utf-8")
            return found

    def rebuild_run(self, run_name: str) -> dict[str, Any] | None:
        run_dir = self._safe_run_dir(run_name)
        if run_dir is None or not (run_dir / "run_info.json").exists():
            return None
        with self.rebuild_lock:
            from bapta.pipeline import rebuild_run_outputs
            qc = rebuild_run_outputs(run_dir)
            qc["needs_rebuild"] = False
            (run_dir / "qc_state.json").write_text(json.dumps(qc, indent=2), encoding="utf-8")
        return self.get_run_detail(run_name)

    def delete_run(self, run_name: str) -> bool:
        with self.lock:
            if run_name in self.active and self.active[run_name]["state"] == "running":
                return False
            self.active.pop(run_name, None)
        run_dir = self._safe_run_dir(run_name)
        if run_dir is not None and run_dir.is_dir():
            shutil.rmtree(run_dir, ignore_errors=True)
            return True
        return False


def _build_condition_summary(wide_csv: Path, mode: str) -> list[dict[str, Any]]:
    if not wide_csv.exists() or wide_csv.stat().st_size == 0:
        return []
    try:
        df = pd.read_csv(wide_csv)
    except pd.errors.EmptyDataError:
        return []
    if df.empty or "Folder" not in df.columns:
        return []
    base_col = "Ediast (mV)" if mode == "paced" else "MDP (mV)"
    cols = [base_col, "Peak (mV)", "APA (mV)", "dV/dt max (V/s)", "Negative dV/dt max (V/s)",
            "APD 90 (ms)", "Triangulation (ms)", "SD1 (ms)", "SD2 (ms)"]
    if mode == "spontaneous":
        cols.append("Frequency (Hz)")

    rows: list[dict[str, Any]] = []
    for cond, grp in df.groupby("Folder", sort=False):
        row: dict[str, Any] = {"condition": str(cond), "n": int(len(grp))}
        for c in cols:
            if c not in grp.columns:
                continue
            vals = pd.to_numeric(grp[c], errors="coerce").dropna().to_numpy(dtype=float)
            if len(vals) == 0:
                row[c] = None
            else:
                sem = float(np.std(vals, ddof=1) / np.sqrt(len(vals))) if len(vals) > 1 else 0.0
                row[c] = {"mean": round(float(np.mean(vals)), 3), "sem": round(sem, 3)}
        rows.append(row)
    return rows


def create_app(results_dir: Path | None = None) -> Flask:
    flask_app = Flask(__name__, static_folder=None)
    mgr = RunManager(results_dir or RESULTS_DIR)
    flask_app.config["RUN_MANAGER"] = mgr

    def _config_from_payload(payload: dict[str, Any]) -> AnalysisConfig:
        data_path = str(payload.get("data_path") or "").strip()
        if not data_path:
            raise ValueError("Please choose a data folder first.")
        cfg_data = dict(payload)
        cfg_data["data_path"] = data_path
        if not cfg_data.get("output_path"):
            cfg_data["output_path"] = str(mgr.results_dir / "run_preview")
        if cfg_data.get("stim_end_ms") in ("", None):
            cfg_data["stim_end_ms"] = None
        return AnalysisConfig.from_dict(cfg_data)

    @flask_app.get("/")
    def index():
        return send_from_directory(UI_DIR, "index.html")

    @flask_app.get("/ui/<path:filename>")
    def ui_assets(filename: str):
        return send_from_directory(UI_DIR, filename)

    @flask_app.get("/api/bootstrap")
    def api_bootstrap():
        demos = []
        for label, rel, mode in [
            ("Demo: Paced (GP, hiPSC-CM, Rat)", "demo_data/paced", "paced"),
            ("Demo: Spontaneous (Mouse SAN)", "demo_data/spontaneous", "spontaneous"),
        ]:
            p = ROOT / rel
            if p.is_dir():
                demos.append({"label": label, "path": str(p), "mode": mode})
        settings = _load_local_settings()
        recent = [p for p in settings.get("recent_folders", []) if Path(p).is_dir()]
        return jsonify({
            "version": __version__,
            "available_apds": list(AVAILABLE_APD_VALUES),
            "default_apds": list(DEFAULT_APD_VALUES),
            "demo_folders": demos,
            "recent_folders": recent,
            "active_runs": mgr.active_runs(),
            "runs": mgr.list_runs(),
            "results_dir": str(mgr.results_dir),
        })

    @flask_app.post("/api/choose-folder")
    def api_choose_folder():
        body = request.get_json(silent=True) or {}
        title = str(body.get("title") or "Choose recording folder")
        start_raw = str(body.get("start") or "")
        start = Path(start_raw) if start_raw and Path(start_raw).is_dir() else ROOT
        try:
            chosen = native_dialog.choose_folder(title, start)
        except native_dialog.Unavailable as exc:
            return jsonify({"error": str(exc)}), 400
        return jsonify({"path": str(chosen) if chosen else None})

    @flask_app.post("/api/preflight")
    def api_preflight():
        payload = request.get_json(silent=True) or {}
        try:
            cfg = _config_from_payload(payload)
        except Exception as exc:
            return jsonify({"error": str(exc)}), 400
        report = run_preflight(cfg)
        out = report.to_dict()
        out["cli_command"] = " ".join(shlex.quote(a) for a in cfg.to_cli_args())
        return jsonify(out)

    @flask_app.get("/api/runs")
    def api_list_runs():
        return jsonify({"runs": mgr.list_runs(), "active_runs": mgr.active_runs()})

    @flask_app.post("/api/runs")
    def api_start_run():
        payload = request.get_json(silent=True) or {}
        try:
            cfg = _config_from_payload(payload)
        except Exception as exc:
            return jsonify({"error": str(exc)}), 400
        pf = run_preflight(cfg)
        if not pf.can_start:
            msg = pf.global_warnings[0] if pf.global_warnings else "No runnable recordings found."
            return jsonify({"error": msg, "preflight": pf.to_dict()}), 400
        run_name = mgr.start_run(cfg)
        return jsonify({"run_name": run_name})

    @flask_app.get("/api/runs/<run_name>")
    def api_get_run(run_name: str):
        detail = mgr.get_run_detail(run_name)
        if detail is None:
            return jsonify({"error": f"Run not found: {run_name}"}), 404
        return jsonify(detail)

    @flask_app.post("/api/runs/<run_name>/cancel")
    def api_cancel_run(run_name: str):
        ok = mgr.cancel_run(run_name)
        return jsonify({"cancelled": ok})

    @flask_app.delete("/api/runs/<run_name>")
    def api_delete_run(run_name: str):
        ok = mgr.delete_run(run_name)
        if not ok:
            return jsonify({"error": "Could not delete run (it may still be running)."}), 400
        return jsonify({"deleted": True})

    @flask_app.post("/api/runs/<run_name>/qc")
    def api_update_qc(run_name: str):
        body = request.get_json(silent=True) or {}
        rec_id = str(body.get("id") or "")
        if not rec_id:
            return jsonify({"error": "Recording id is required."}), 400
        updated = mgr.update_qc(
            run_name,
            rec_id=rec_id,
            excluded=body.get("excluded"),
            note=body.get("note"),
        )
        if updated is None:
            return jsonify({"error": "Recording not found."}), 404
        return jsonify({"recording": updated, "needs_rebuild": True})

    @flask_app.post("/api/runs/<run_name>/rebuild")
    def api_rebuild_run(run_name: str):
        detail = mgr.rebuild_run(run_name)
        if detail is None:
            return jsonify({"error": f"Run not found: {run_name}"}), 404
        return jsonify(detail)

    @flask_app.get("/api/runs/<run_name>/file/<path:rel_path>")
    def api_run_file(run_name: str, rel_path: str):
        run_dir = mgr._safe_run_dir(run_name)
        if run_dir is None or not run_dir.is_dir():
            return jsonify({"error": "Run not found."}), 404
        target = (run_dir / rel_path).resolve()
        try:
            target.relative_to(run_dir.resolve())
        except ValueError:
            return jsonify({"error": "Invalid path."}), 400
        if not target.is_file():
            return jsonify({"error": "File not found."}), 404
        as_download = request.args.get("download") == "1"
        return send_file(target, as_attachment=as_download, download_name=target.name)

    return flask_app


def run_server(port: int = 8766, open_browser: bool = True) -> None:
    native_dialog.prepare_in_background()
    atexit.register(native_dialog.stop_helper)

    flask_app = create_app()
    url = f"http://127.0.0.1:{port}"
    print(f"BAPTA v{__version__} running at {url}")
    print("Press Ctrl+C to stop.")
    if open_browser:
        threading.Timer(0.7, lambda: webbrowser.open(url)).start()
    flask_app.run(host="127.0.0.1", port=port, debug=False, threaded=True, use_reloader=False)


def main() -> None:
    parser = argparse.ArgumentParser(description="BAPTA local web interface")
    parser.add_argument("--port", type=int, default=8766, help="Port on 127.0.0.1 (default: 8766)")
    parser.add_argument("--no-browser", action="store_true", help="Do not open a browser window automatically")
    args = parser.parse_args()
    run_server(port=args.port, open_browser=not args.no_browser)


if __name__ == "__main__":
    main()
