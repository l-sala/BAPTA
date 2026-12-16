"""Pre-flight validation before running a BAPTA batch analysis.

Mirrors the ECC / AUTOMEA workflow: inspect every recording before compute so mode
mismatches, unreadable files, missing stimulus metadata, and short sweep counts are
surfaced clearly up front.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

from .config import AnalysisConfig, RecordingMode
from .io import (
    discover_recordings,
    inspect_abf_header,
    load_paced_recording,
    load_spontaneous_recording,
    parse_condition_tokens,
)


@dataclass
class PreflightItem:
    condition: str
    filename: str
    filepath: str
    extension: str
    size_bytes: int
    status: str                  # "ok", "check", "failed"
    sampling_rate_hz: float | None = None
    n_sweeps: int | None = None
    duration_ms: float | None = None
    stim_interval_ms: str | None = None
    detected_mode_hint: str | None = None
    issues: list[str] = field(default_factory=list)

    def to_dict(self) -> dict[str, Any]:
        return {
            "condition": self.condition,
            "filename": self.filename,
            "filepath": self.filepath,
            "extension": self.extension,
            "size_bytes": self.size_bytes,
            "status": self.status,
            "sampling_rate_hz": round(self.sampling_rate_hz, 1) if self.sampling_rate_hz else None,
            "n_sweeps": self.n_sweeps,
            "duration_ms": round(self.duration_ms, 2) if self.duration_ms is not None else None,
            "stim_interval_ms": self.stim_interval_ms,
            "detected_mode_hint": self.detected_mode_hint,
            "issues": list(self.issues),
        }


@dataclass
class PreflightReport:
    data_path: str
    recording_mode: str
    file_format: str
    items: list[PreflightItem]
    conditions: list[str]
    global_warnings: list[str] = field(default_factory=list)

    @property
    def n_total(self) -> int:
        return len(self.items)

    @property
    def n_ok(self) -> int:
        return sum(1 for it in self.items if it.status == "ok")

    @property
    def n_check(self) -> int:
        return sum(1 for it in self.items if it.status == "check")

    @property
    def n_failed(self) -> int:
        return sum(1 for it in self.items if it.status == "failed")

    @property
    def n_runnable(self) -> int:
        return self.n_ok + self.n_check

    @property
    def can_start(self) -> bool:
        return self.n_runnable > 0

    def to_dict(self) -> dict[str, Any]:
        return {
            "data_path": self.data_path,
            "recording_mode": self.recording_mode,
            "file_format": self.file_format,
            "conditions": self.conditions,
            "n_total": self.n_total,
            "n_ok": self.n_ok,
            "n_check": self.n_check,
            "n_failed": self.n_failed,
            "n_runnable": self.n_runnable,
            "can_start": self.can_start,
            "global_warnings": list(self.global_warnings),
            "items": [it.to_dict() for it in self.items],
        }


def run_preflight(config: AnalysisConfig) -> PreflightReport:
    """Validate all recordings under config.data_path before launching analysis."""
    root = Path(config.data_path)
    global_warnings: list[str] = []

    if not root.exists() or not root.is_dir():
        return PreflightReport(
            data_path=str(root),
            recording_mode=config.recording_mode.value,
            file_format=config.file_format.value,
            items=[],
            conditions=[],
            global_warnings=[f"Data folder not found: {root}"],
        )

    discovered = discover_recordings(root, config.file_format)
    if not discovered:
        return PreflightReport(
            data_path=str(root),
            recording_mode=config.recording_mode.value,
            file_format=config.file_format.value,
            items=[],
            conditions=[],
            global_warnings=[
                f"No {config.file_format.value} recordings found in {root} or its immediate subfolders."
            ],
        )

    conditions = sorted({d.condition for d in discovered})
    token_counts = {len(parse_condition_tokens(c)) for c in conditions}
    if len(token_counts) > 1:
        global_warnings.append(
            "Condition folder names have different numbers of underscore-separated fields "
            f"({sorted(token_counts)}); missing fields will be left blank in combined tables."
        )

    items: list[PreflightItem] = []
    for disc in discovered:
        fp = disc.filepath
        size_bytes = fp.stat().st_size if fp.exists() else 0
        issues: list[str] = []
        status = "ok"
        sampling_rate_hz: float | None = None
        n_sweeps: int | None = None
        duration_ms: float | None = None
        stim_interval_ms: str | None = None
        mode_hint: str | None = None

        try:
            if disc.extension == ".abf":
                info = inspect_abf_header(fp, channel=config.channel)
                sampling_rate_hz = info["sampling_rate_hz"]
                n_sweeps = info["n_sweeps"]
                duration_ms = info["duration_ms"]
                mode_hint = "paced" if n_sweeps > 1 else "spontaneous"

                if not info["channel_valid"]:
                    status = "failed"
                    issues.append(
                        f"Requested channel {config.channel}, but file only has {info['channel_count']} channel(s)."
                    )

                if config.recording_mode == RecordingMode.PACED:
                    if n_sweeps == 1:
                        status = "failed"
                        issues.append(
                            "Single-sweep recording (likely spontaneous gap-free) selected in paced mode."
                        )
                    elif n_sweeps < config.sweeps:
                        status = "failed"
                        issues.append(
                            f"Only {n_sweeps} sweep(s) available; steady-state setting requires {config.sweeps}."
                        )
                    else:
                        if n_sweeps < config.sweeps_sd:
                            issues.append(
                                f"{n_sweeps} sweeps (< {config.sweeps_sd} requested for SD1/SD2); "
                                f"will compute BVR on available sweeps."
                            )
                            status = "check"
                        if config.stim_end_ms is not None:
                            stim_interval_ms = f"manual -> {config.stim_end_ms:g} ms"
                        elif info["stim_start_ms"] is not None and info["stim_end_ms"] is not None:
                            stim_interval_ms = (
                                f"{info['stim_start_ms']:.2f}–{info['stim_end_ms']:.2f} ms ({info['stim_source']})"
                            )
                        else:
                            stim_interval_ms = "not detected"
                            issues.append(
                                "No pacing epoch found in ABF header; will search from sweep start "
                                "(set stim end ms in Advanced if stimulus artifact interferes)."
                            )
                            if status == "ok":
                                status = "check"
                else:
                    # Spontaneous mode
                    if n_sweeps > 1:
                        issues.append(
                            f"File contains {n_sweeps} episodic sweeps (looks like a paced recording); "
                            "will concatenate sweeps if run in spontaneous mode."
                        )
                        status = "check"
                    if duration_ms < config.min_peak_distance_ms * 3:
                        status = "failed"
                        issues.append(
                            f"Recording duration ({duration_ms:.0f} ms) is too short for >= 3 spontaneous beats."
                        )
            else:
                # CSV / TXT check
                if config.recording_mode == RecordingMode.PACED:
                    rec = load_paced_recording(fp, disc.condition, config)
                    sampling_rate_hz = rec.sampling_rate_hz
                    n_sweeps = rec.n_sweeps
                    duration_ms = float(rec.time_ms[-1] - rec.time_ms[0])
                    mode_hint = "paced" if n_sweeps > 1 else "spontaneous"
                    if n_sweeps < config.sweeps:
                        status = "failed"
                        issues.append(
                            f"Only {n_sweeps} sweep column(s); steady-state setting requires {config.sweeps}."
                        )
                    elif n_sweeps < config.sweeps_sd:
                        issues.append(
                            f"{n_sweeps} sweeps (< {config.sweeps_sd} for SD1/SD2); will use available sweeps."
                        )
                        status = "check"
                    if config.stim_end_ms is not None:
                        stim_interval_ms = f"manual -> {config.stim_end_ms:g} ms"
                    else:
                        stim_interval_ms = "0 ms (CSV/TXT)"
                else:
                    rec = load_spontaneous_recording(fp, disc.condition, config)
                    sampling_rate_hz = rec.sampling_rate_hz
                    n_sweeps = 1
                    duration_ms = rec.duration_ms
                    mode_hint = "spontaneous"
                    if duration_ms < config.min_peak_distance_ms * 3:
                        status = "failed"
                        issues.append(
                            f"Recording duration ({duration_ms:.0f} ms) is too short for >= 3 spontaneous beats."
                        )
        except Exception as exc:
            status = "failed"
            issues.append(f"Unreadable file: {exc}")

        items.append(
            PreflightItem(
                condition=disc.condition,
                filename=fp.name,
                filepath=str(fp),
                extension=disc.extension,
                size_bytes=size_bytes,
                status=status,
                sampling_rate_hz=sampling_rate_hz,
                n_sweeps=n_sweeps,
                duration_ms=duration_ms,
                stim_interval_ms=stim_interval_ms,
                detected_mode_hint=mode_hint,
                issues=issues,
            )
        )

    # Check if every file looks like the opposite mode
    if items:
        hints = [it.detected_mode_hint for it in items if it.detected_mode_hint]
        if hints and all(h != config.recording_mode.value for h in hints):
            other = "Spontaneous (gap-free)" if config.recording_mode == RecordingMode.PACED else "Paced (triggered)"
            global_warnings.append(
                f"Every recording looks like a {other} file. Check the recording mode switch before starting."
            )

    return PreflightReport(
        data_path=str(root),
        recording_mode=config.recording_mode.value,
        file_format=config.file_format.value,
        items=items,
        conditions=conditions,
        global_warnings=global_warnings,
    )
