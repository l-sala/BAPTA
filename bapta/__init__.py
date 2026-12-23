"""BAPTA: Batch Action Potential Analyzer (v2.0)."""

from .config import AnalysisConfig, FileFormat, RecordingMode, SaveMode

__version__ = "2.1.0"
__all__ = [
    "__version__",
    "AnalysisConfig",
    "FileFormat",
    "RecordingMode",
    "SaveMode",
]
