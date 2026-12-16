"""Data discovery and loading for ABF (v1/v2), CSV, and TXT patch-clamp recordings."""

from __future__ import annotations

import logging
import re
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
import pyabf

from .config import AnalysisConfig, CSV_SEPARATORS, FileFormat

logger = logging.getLogger(__name__)

SUPPORTED_EXTENSIONS = (".abf", ".csv", ".txt")


@dataclass
class DiscoveredFile:
    condition: str
    filepath: Path
    extension: str


@dataclass
class PacedRecording:
    """Episodic (triggered/paced) recording: time vector (ms) and 2D voltage array (n_points, n_sweeps)."""

    filepath: Path
    condition: str
    time_ms: np.ndarray          # shape (n_points,)
    sweeps_mv: np.ndarray        # shape (n_points, n_sweeps)
    si_ms: float
    stim_start_ms: float | None
    stim_end_ms: float | None
    stim_source: str             # "manual", "abf_epochs_step", "abf_epochs_v1", "abf_dac", "none"
    metadata: dict[str, Any] = field(default_factory=dict)

    @property
    def n_points(self) -> int:
        return int(self.sweeps_mv.shape[0])

    @property
    def n_sweeps(self) -> int:
        return int(self.sweeps_mv.shape[1])

    @property
    def sampling_rate_hz(self) -> float:
        return 1000.0 / self.si_ms if self.si_ms > 0 else 0.0


@dataclass
class SpontaneousRecording:
    """Continuous (gap-free) spontaneous recording: 1D time (ms) and voltage (mV)."""

    filepath: Path
    condition: str
    time_ms: np.ndarray          # shape (n_points,)
    voltage_mv: np.ndarray       # shape (n_points,)
    si_ms: float
    metadata: dict[str, Any] = field(default_factory=dict)

    @property
    def n_points(self) -> int:
        return int(self.voltage_mv.shape[0])

    @property
    def duration_ms(self) -> float:
        return float(self.time_ms[-1] - self.time_ms[0]) if len(self.time_ms) > 1 else 0.0

    @property
    def sampling_rate_hz(self) -> float:
        return 1000.0 / self.si_ms if self.si_ms > 0 else 0.0


# ---------------------------------------------------------------------------
# Discovery
# ---------------------------------------------------------------------------

def _matches_format(path: Path, file_format: FileFormat) -> bool:
    if not path.is_file():
        return False
    name = path.name
    if name.startswith(".") or name.startswith("~$") or name == "Icon\r":
        return False
    ext = path.suffix.lower()
    if file_format == FileFormat.AUTO:
        return ext in SUPPORTED_EXTENSIONS
    return ext == file_format.value


def discover_recordings(
    data_path: Path | str,
    file_format: FileFormat = FileFormat.AUTO,
) -> list[DiscoveredFile]:
    """Discover recordings organized either in condition subfolders or directly in data_path.

    Layout 1 (standard BAPTA):
        data_path/
            GP_CTR_1Hz/file1.abf
            GP_DRUG_1Hz/file2.abf

    Layout 2 (single condition folder selected directly):
        data_path/file1.abf
        -> condition defaults to data_path.name
    """
    root = Path(data_path)
    if not root.is_dir():
        return []

    found: list[DiscoveredFile] = []

    subdirs = sorted(
        p for p in root.iterdir()
        if p.is_dir() and not p.name.startswith(".") and p.name not in ("__pycache__",)
    )
    for sub in subdirs:
        sub_files = sorted(p for p in sub.iterdir() if _matches_format(p, file_format))
        for fp in sub_files:
            found.append(DiscoveredFile(condition=sub.name, filepath=fp, extension=fp.suffix.lower()))

    # Also check direct files in root if no subfolder files were found (or alongside)
    direct_files = sorted(p for p in root.iterdir() if _matches_format(p, file_format))
    if direct_files:
        cond_name = root.name or "default"
        for fp in direct_files:
            found.append(DiscoveredFile(condition=cond_name, filepath=fp, extension=fp.suffix.lower()))

    return found


def parse_condition_tokens(folder_name: str) -> list[str]:
    """Split a condition folder name into metadata tokens on underscores or whitespace."""
    tokens = [t for t in re.split(r"[_\s]+", folder_name.strip()) if t]
    return tokens or [folder_name]


# ---------------------------------------------------------------------------
# ABF stimulus epoch extraction
# ---------------------------------------------------------------------------

def detect_abf_stimulus(abf: pyabf.ABF, si_ms: float) -> tuple[float | None, float | None, str]:
    """Extract stimulus pulse (start_ms, end_ms, source) cleanly from pyabf epochs or DAC waveform.

    Handles both:
    - ABF v2.x: explicit DAC step epoch where level differs from baseline (epoch 0).
    - ABF v1.x: epoch boundaries still mark the stimulus pulse in epoch 1 even when pyabf
      reports identical constant levels across epochs.
    """
    try:
        abf.setSweep(0)
        epochs = abf.sweepEpochs
        p1s = list(epochs.p1s)
        p2s = list(epochs.p2s)
        levels = list(epochs.levels)
        n_pts = abf.sweepPointCount

        if len(p1s) >= 2:
            base_level = levels[0]
            # 1. Explicit non-baseline step epoch (standard ABF v2.x)
            for p1, p2, lvl in zip(p1s[1:], p2s[1:], levels[1:]):
                dur_ms = (p2 - p1) * si_ms
                if abs(lvl - base_level) > 1e-9 and 0 < dur_ms <= 100.0 and p2 < n_pts:
                    return round(float(p1 * si_ms), 4), round(float(p2 * si_ms), 4), "abf_epochs_step"

            # 2. ABF v1.x fallback: epoch 1 is a short pulse (< 50 ms) bounded by holding epochs
            if len(p1s) >= 3:
                p1, p2 = p1s[1], p2s[1]
                dur_ms = (p2 - p1) * si_ms
                if p1 > 0 and 0 < dur_ms <= 50.0 and p2 < n_pts * 0.5:
                    return round(float(p1 * si_ms), 4), round(float(p2 * si_ms), 4), "abf_epochs_v1"

        # 3. Direct DAC command waveform check (sweepC)
        sweep_c = abf.sweepC
        if sweep_c is not None and len(sweep_c) == n_pts:
            diff = np.abs(sweep_c - sweep_c[0])
            active = np.where(diff > 1e-9)[0]
            if len(active) > 0:
                p1 = int(active[0])
                p2 = int(active[-1]) + 1
                dur_ms = (p2 - p1) * si_ms
                if 0 < dur_ms <= 100.0 and p2 < n_pts:
                    return round(float(p1 * si_ms), 4), round(float(p2 * si_ms), 4), "abf_dac"
    except Exception as exc:
        logger.debug("ABF stimulus epoch inspection failed: %s", exc)

    return None, None, "none"


# ---------------------------------------------------------------------------
# CSV / TXT parsing
# ---------------------------------------------------------------------------

def _read_delimited_numeric(filepath: Path, min_cols: int = 2) -> pd.DataFrame:
    """Load a numeric CSV/TXT file with automatic separator and optional header detection."""
    last_err: Exception | None = None
    for sep in CSV_SEPARATORS:
        try:
            df = pd.read_csv(filepath, sep=sep, header=None, engine="python", comment="#")
            if df.shape[1] < min_cols or df.empty:
                continue
            # Drop completely empty trailing columns (e.g. trailing delimiter)
            df = df.dropna(axis=1, how="all")
            if df.shape[1] < min_cols:
                continue

            # Detect optional header row: if row 0 is non-numeric but row 1 is numeric, drop row 0
            row0_num = pd.to_numeric(df.iloc[0], errors="coerce")
            if row0_num.isna().any() and len(df) > 1:
                row1_num = pd.to_numeric(df.iloc[1], errors="coerce")
                if row1_num.notna().all():
                    df = df.iloc[1:].reset_index(drop=True)

            # Convert all columns to float
            out = pd.DataFrame()
            bad_col = False
            for idx in range(df.shape[1]):
                col = pd.to_numeric(df.iloc[:, idx], errors="coerce")
                if col.isna().mean() > 0.05:
                    bad_col = True
                    break
                out[idx] = col.to_numpy(dtype=float)
            if bad_col:
                continue

            # Drop occasional trailing blank rows
            out = out.dropna(how="any").reset_index(drop=True)
            if len(out) < 10:
                continue
            return out
        except Exception as exc:
            last_err = exc
            continue

    raise ValueError(
        f"Could not parse {filepath.name} as a numeric table with >= {min_cols} columns"
        + (f" ({last_err})" if last_err else "")
    )


# ---------------------------------------------------------------------------
# Recording loaders
# ---------------------------------------------------------------------------

def inspect_abf_header(filepath: Path, channel: int = 0) -> dict[str, Any]:
    """Fast header inspection for pre-flight checks without copying all sweeps."""
    abf = pyabf.ABF(str(filepath))
    si_ms = 1000.0 / float(abf.dataRate)
    stim_start_ms, stim_end_ms, stim_source = detect_abf_stimulus(abf, si_ms)
    return {
        "abf_version": abf.abfVersionString,
        "sampling_rate_hz": float(abf.dataRate),
        "si_ms": si_ms,
        "n_sweeps": int(abf.sweepCount),
        "n_points": int(abf.sweepPointCount),
        "duration_ms": float((abf.sweepPointCount - 1) * si_ms),
        "channel_count": int(abf.channelCount),
        "adc_units": list(abf.adcUnits),
        "stim_start_ms": stim_start_ms,
        "stim_end_ms": stim_end_ms,
        "stim_source": stim_source,
        "channel_valid": channel < abf.channelCount,
    }


def load_paced_recording(
    filepath: Path | str,
    condition: str,
    config: AnalysisConfig,
) -> PacedRecording:
    """Load an episodic (paced) recording from ABF, CSV, or TXT."""
    fp = Path(filepath)
    ext = fp.suffix.lower()

    if ext == ".abf":
        abf = pyabf.ABF(str(fp))
        if config.channel >= abf.channelCount:
            raise ValueError(
                f"{fp.name} has {abf.channelCount} channel(s); requested channel {config.channel}"
            )
        si_ms = 1000.0 / float(abf.dataRate)
        n_pts = int(abf.sweepPointCount)
        n_sweeps = int(abf.sweepCount)

        sweeps_mv = np.empty((n_pts, n_sweeps), dtype=float)
        for s in range(n_sweeps):
            abf.setSweep(s, channel=config.channel)
            sweeps_mv[:, s] = abf.sweepY
        time_ms = np.arange(n_pts, dtype=float) * si_ms

        if config.stim_end_ms is not None:
            stim_start_ms = None
            stim_end_ms = float(config.stim_end_ms)
            stim_source = "manual"
        else:
            stim_start_ms, stim_end_ms, stim_source = detect_abf_stimulus(abf, si_ms)

        meta = {
            "abf_version": abf.abfVersionString,
            "channel": config.channel,
            "adc_unit": abf.adcUnits[config.channel] if config.channel < len(abf.adcUnits) else "mV",
            "sampling_rate_hz": float(abf.dataRate),
        }
        return PacedRecording(
            filepath=fp,
            condition=condition,
            time_ms=time_ms,
            sweeps_mv=sweeps_mv,
            si_ms=si_ms,
            stim_start_ms=stim_start_ms,
            stim_end_ms=stim_end_ms,
            stim_source=stim_source,
            metadata=meta,
        )

    # CSV / TXT
    df = _read_delimited_numeric(fp, min_cols=2)
    time_ms = df.iloc[:, 0].to_numpy(dtype=float) * config.time_scale_to_ms
    if len(time_ms) < 2:
        raise ValueError(f"{fp.name} has fewer than 2 time samples")
    diffs = np.diff(time_ms)
    si_ms = float(np.median(diffs[diffs > 0])) if np.any(diffs > 0) else 0.0
    if si_ms <= 0:
        raise ValueError(f"{fp.name} has non-increasing timestamps")
    sweeps_mv = df.iloc[:, 1:].to_numpy(dtype=float)

    stim_start_ms = None
    stim_end_ms = float(config.stim_end_ms) if config.stim_end_ms is not None else 0.0
    stim_source = "manual" if config.stim_end_ms is not None else "none"

    return PacedRecording(
        filepath=fp,
        condition=condition,
        time_ms=time_ms,
        sweeps_mv=sweeps_mv,
        si_ms=si_ms,
        stim_start_ms=stim_start_ms,
        stim_end_ms=stim_end_ms,
        stim_source=stim_source,
        metadata={"sampling_rate_hz": 1000.0 / si_ms, "time_unit": config.time_unit},
    )


def load_spontaneous_recording(
    filepath: Path | str,
    condition: str,
    config: AnalysisConfig,
) -> SpontaneousRecording:
    """Load a continuous (gap-free / spontaneous) recording from ABF, CSV, or TXT."""
    fp = Path(filepath)
    ext = fp.suffix.lower()

    if ext == ".abf":
        abf = pyabf.ABF(str(fp))
        if config.channel >= abf.channelCount:
            raise ValueError(
                f"{fp.name} has {abf.channelCount} channel(s); requested channel {config.channel}"
            )
        si_ms = 1000.0 / float(abf.dataRate)
        if abf.sweepCount == 1:
            abf.setSweep(0, channel=config.channel)
            voltage_mv = np.asarray(abf.sweepY, dtype=float)
        else:
            # Concatenate multi-sweep continuous recordings cleanly
            chunks = []
            for s in range(abf.sweepCount):
                abf.setSweep(s, channel=config.channel)
                chunks.append(np.asarray(abf.sweepY, dtype=float))
            voltage_mv = np.concatenate(chunks)
        time_ms = np.arange(len(voltage_mv), dtype=float) * si_ms
        meta = {
            "abf_version": abf.abfVersionString,
            "channel": config.channel,
            "n_sweeps_raw": int(abf.sweepCount),
            "sampling_rate_hz": float(abf.dataRate),
        }
        return SpontaneousRecording(
            filepath=fp,
            condition=condition,
            time_ms=time_ms,
            voltage_mv=voltage_mv,
            si_ms=si_ms,
            metadata=meta,
        )

    # CSV / TXT
    df = _read_delimited_numeric(fp, min_cols=2)
    time_ms = df.iloc[:, 0].to_numpy(dtype=float) * config.time_scale_to_ms
    voltage_mv = df.iloc[:, 1].to_numpy(dtype=float)
    diffs = np.diff(time_ms)
    si_ms = float(np.median(diffs[diffs > 0])) if np.any(diffs > 0) else 0.0
    if si_ms <= 0:
        raise ValueError(f"{fp.name} has non-increasing timestamps")
    return SpontaneousRecording(
        filepath=fp,
        condition=condition,
        time_ms=time_ms,
        voltage_mv=voltage_mv,
        si_ms=si_ms,
        metadata={"sampling_rate_hz": 1000.0 / si_ms, "time_unit": config.time_unit},
    )
