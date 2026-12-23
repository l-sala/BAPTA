"""Tests for CSV / TXT layout detection: separators, decimal marks, headers, encodings and gaps."""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest

from bapta.config import AnalysisConfig, RecordingMode
from bapta.io import load_paced_recording, load_spontaneous_recording

TIME_S = np.arange(100) * 0.0002
VOLTAGE = np.random.default_rng(0).normal(-80, 1, (100, 7)).round(3)
PACED = AnalysisConfig(recording_mode=RecordingMode.PACED, time_unit="s")
SPONTANEOUS = AnalysisConfig(recording_mode=RecordingMode.SPONTANEOUS, time_unit="s")


def _rows(sep=",", decimal=".", n_sweeps=7, end="") -> list[str]:
    return [
        sep.join(f"{x:.4f}".replace(".", decimal) for x in (t, *v[:n_sweeps])) + end
        for t, v in zip(TIME_S, VOLTAGE)
    ]


def _write(path: Path, rows: list[str], encoding="utf-8") -> Path:
    path.write_text("\n".join(rows) + "\n", encoding=encoding)
    return path


@pytest.mark.parametrize("sep, decimal", [
    (",", "."), (";", "."), (";", ","), ("\t", "."), ("\t", ","), (" ", "."), (" ", ","),
])
@pytest.mark.parametrize("with_header", [False, True])
def test_layouts(tmp_path, sep, decimal, with_header):
    header = [sep.join(["Time"] + [f"V{i}" for i in range(7)])] if with_header else []
    rec = load_paced_recording(_write(tmp_path / "a.csv", header + _rows(sep, decimal)), "c", PACED)
    assert rec.si_ms == pytest.approx(0.2)
    np.testing.assert_allclose(rec.time_ms, TIME_S * 1000, atol=1e-9)
    np.testing.assert_allclose(rec.sweeps_mv, VOLTAGE)


@pytest.mark.parametrize("sep, decimal", [(",", "."), (";", ","), ("\t", ",")])
def test_spontaneous_two_columns(tmp_path, sep, decimal):
    path = _write(tmp_path / "a.txt", _rows(sep, decimal, n_sweeps=1))
    np.testing.assert_allclose(load_spontaneous_recording(path, "c", SPONTANEOUS).voltage_mv, VOLTAGE[:, 0])


def test_comments_and_trailing_separator(tmp_path):
    path = _write(tmp_path / "a.csv", ["# exported data", "Time" + ",V" * 7 + ","] + _rows(end=","))
    assert load_paced_recording(path, "c", PACED).sweeps_mv.shape == (100, 7)


@pytest.mark.parametrize("encoding", ["utf-8-sig", "latin-1"])
def test_header_encodings(tmp_path, encoding):
    path = _write(tmp_path / "a.csv", ["Time (µs)" + ",V" * 7] + _rows(), encoding)
    assert load_paced_recording(path, "c", PACED).n_points == 100


def test_incomplete_rows_are_dropped_only_at_the_end(tmp_path):
    rows = _rows()
    rows[-3:] = [r.rsplit(",", 1)[0] + "," for r in rows[-3:]]
    assert load_paced_recording(_write(tmp_path / "end.csv", rows), "c", PACED).n_points == 97

    rows = _rows()
    rows[60] = rows[60].rsplit(",", 1)[0] + ","
    with pytest.raises(ValueError, match="first at data row 61"):
        load_paced_recording(_write(tmp_path / "middle.csv", rows), "c", PACED)


def test_text_is_rejected(tmp_path):
    path = _write(tmp_path / "a.csv", ["these are", "not numbers", "at all"])
    with pytest.raises(ValueError, match="Could not parse a.csv as a numeric table"):
        load_paced_recording(path, "c", PACED)


def test_time_must_increase(tmp_path):
    rows = _rows()
    rows[50] = rows[49]
    path = _write(tmp_path / "a.csv", rows)
    for load, config in ((load_paced_recording, PACED), (load_spontaneous_recording, SPONTANEOUS)):
        with pytest.raises(ValueError, match="non-increasing"):
            load(path, "c", config)
