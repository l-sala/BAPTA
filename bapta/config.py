"""Configuration and defaults for BAPTA v2.0."""

from __future__ import annotations

from dataclasses import dataclass, field
from enum import Enum
from pathlib import Path
from typing import Any


AVAILABLE_APD_VALUES: tuple[int, ...] = (5, 10, 20, 30, 40, 50, 60, 70, 75, 80, 85, 90, 95)
DEFAULT_APD_VALUES: tuple[int, ...] = (10, 30, 50, 70, 90)
# (separator, decimal mark) pairs for CSV/TXT files, tried in this order. Semicolon and tab come
# before comma so that a decimal comma ("0,0002;-80,1") is never mistaken for a separator.
CSV_LAYOUTS: tuple[tuple[str, str], ...] = (
    (";", "."), (";", ","),
    ("\t", "."), ("\t", ","),
    (",", "."),
    (r"\s+", "."), (r"\s+", ","),
)


class RecordingMode(str, Enum):
    PACED = "paced"
    SPONTANEOUS = "spontaneous"


class FileFormat(str, Enum):
    AUTO = "auto"
    ABF = ".abf"
    CSV = ".csv"
    TXT = ".txt"


class SaveMode(str, Enum):
    SS = "SS"
    ALL = "All"


@dataclass
class AnalysisConfig:
    """Complete, serializable configuration for a BAPTA analysis run."""

    data_path: Path = field(default_factory=lambda: Path("data"))
    output_path: Path = field(default_factory=lambda: Path("results"))
    recording_mode: RecordingMode = RecordingMode.PACED
    file_format: FileFormat = FileFormat.ABF
    apd_values: tuple[int, ...] = DEFAULT_APD_VALUES
    sweeps: int = 5
    sweeps_sd: int = 30
    save_mode: SaveMode = SaveMode.SS
    save_representatives: bool = True
    time_unit: str = "s"  # "s" or "ms" for CSV/TXT files
    channel: int = 0

    # Paced-mode options
    stim_end_ms: float | None = None  # None = auto-detect from ABF epochs / trace
    peak_search_frac: float = 0.25
    ediast_quantile: float = 0.55
    dvdt_filter: str = "none"  # "none" or "savgol"
    dvdt_artifact_dip_vs: float = -1.0

    # Spontaneous (gap-free) options
    min_peak_height_mv: float = -10.0
    min_prominence_mv: float = 20.0
    min_peak_distance_ms: float = 100.0

    # QC thresholds (flagging warnings & guiding steady-state outlier rejection)
    qc_ediast_min_mv: float = -100.0
    qc_ediast_max_mv: float = -40.0
    qc_apa_min_mv: float = 40.0
    qc_peak_min_mv: float = 0.0
    qc_peak_max_mv: float = 80.0
    qc_dvdt_max_cap_vs: float = 600.0
    qc_ead_rebound_mv: float = 5.0

    # Output generation flags
    generate_plots: bool = True
    generate_report: bool = True

    def __post_init__(self) -> None:
        self.data_path = Path(self.data_path)
        self.output_path = Path(self.output_path)
        if not isinstance(self.recording_mode, RecordingMode):
            self.recording_mode = RecordingMode(str(self.recording_mode).lower())
        if not isinstance(self.file_format, FileFormat):
            raw_fmt = str(self.file_format).lower()
            if raw_fmt not in ("auto", ".abf", ".csv", ".txt") and not raw_fmt.startswith("."):
                raw_fmt = "." + raw_fmt
            self.file_format = FileFormat(raw_fmt)
        if not isinstance(self.save_mode, SaveMode):
            self.save_mode = SaveMode(str(self.save_mode))

        # Always guarantee APD90 is present and sorted uniquely
        apds = sorted({int(v) for v in self.apd_values if 1 <= int(v) <= 99})
        if 90 not in apds:
            apds.append(90)
            apds.sort()
        self.apd_values = tuple(apds)

        self.sweeps = max(1, int(self.sweeps))
        self.sweeps_sd = max(2, int(self.sweeps_sd))
        self.channel = max(0, int(self.channel))
        if self.time_unit not in ("s", "ms"):
            raise ValueError(f"time_unit must be 's' or 'ms', got {self.time_unit!r}")
        if self.dvdt_filter not in ("none", "savgol"):
            raise ValueError(f"dvdt_filter must be 'none' or 'savgol', got {self.dvdt_filter!r}")
        if self.stim_end_ms is not None:
            self.stim_end_ms = float(self.stim_end_ms)

    @property
    def time_scale_to_ms(self) -> float:
        return 1000.0 if self.time_unit == "s" else 1.0

    @property
    def apd_values_with_triangulation(self) -> tuple[int, ...]:
        """APD percentages to compute internally (ensuring 30 and 90 for Triangulation)."""
        vals = set(self.apd_values)
        vals.add(30)
        vals.add(90)
        return tuple(sorted(vals))

    def to_dict(self) -> dict[str, Any]:
        return {
            "data_path": str(self.data_path),
            "output_path": str(self.output_path),
            "recording_mode": self.recording_mode.value,
            "file_format": self.file_format.value,
            "apd_values": list(self.apd_values),
            "sweeps": self.sweeps,
            "sweeps_sd": self.sweeps_sd,
            "save_mode": self.save_mode.value,
            "save_representatives": self.save_representatives,
            "time_unit": self.time_unit,
            "channel": self.channel,
            "stim_end_ms": self.stim_end_ms,
            "peak_search_frac": self.peak_search_frac,
            "ediast_quantile": self.ediast_quantile,
            "dvdt_filter": self.dvdt_filter,
            "dvdt_artifact_dip_vs": self.dvdt_artifact_dip_vs,
            "min_peak_height_mv": self.min_peak_height_mv,
            "min_prominence_mv": self.min_prominence_mv,
            "min_peak_distance_ms": self.min_peak_distance_ms,
            "qc_ediast_min_mv": self.qc_ediast_min_mv,
            "qc_ediast_max_mv": self.qc_ediast_max_mv,
            "qc_apa_min_mv": self.qc_apa_min_mv,
            "qc_peak_min_mv": self.qc_peak_min_mv,
            "qc_peak_max_mv": self.qc_peak_max_mv,
            "qc_dvdt_max_cap_vs": self.qc_dvdt_max_cap_vs,
            "qc_ead_rebound_mv": self.qc_ead_rebound_mv,
            "generate_plots": self.generate_plots,
            "generate_report": self.generate_report,
        }

    @classmethod
    def from_dict(cls, data: dict[str, Any]) -> "AnalysisConfig":
        valid_fields = {f.name for f in cls.__dataclass_fields__.values()}
        filtered = {k: v for k, v in data.items() if k in valid_fields}
        return cls(**filtered)

    def to_cli_args(self) -> list[str]:
        """Return the exact CLI command arguments matching this configuration."""
        args = [
            "python", "-m", "bapta", "analyze",
            "--data", str(self.data_path),
            "--output", str(self.output_path),
            "--mode", self.recording_mode.value,
            "--format", self.file_format.value,
            "--apds", ",".join(str(v) for v in self.apd_values),
            "--sweeps", str(self.sweeps),
            "--sweeps-sd", str(self.sweeps_sd),
        ]
        if self.recording_mode == RecordingMode.SPONTANEOUS:
            args += [
                "--save-mode", self.save_mode.value,
                "--min-peak-height", f"{self.min_peak_height_mv:g}",
                "--min-prominence", f"{self.min_prominence_mv:g}",
                "--min-peak-distance", f"{self.min_peak_distance_ms:g}",
            ]
        else:
            if self.stim_end_ms is not None:
                args += ["--stim-end-ms", f"{self.stim_end_ms:g}"]
            if self.ediast_quantile != 0.55:
                args += ["--ediast-quantile", f"{self.ediast_quantile:g}"]
        if self.dvdt_filter != "none":
            args += ["--dvdt-filter", self.dvdt_filter]
        if self.file_format != FileFormat.ABF and self.time_unit != "s":
            args += ["--time-unit", self.time_unit]
        if self.channel != 0:
            args += ["--channel", str(self.channel)]
        if not self.save_representatives:
            args.append("--no-representatives")
        if not self.generate_plots:
            args.append("--no-plots")
        if not self.generate_report:
            args.append("--no-report")
        return args
