"""Compare BAPTA with the manuscript: manual measurements and results of the R version.

Analyses every recording in manuscript/raw_data and prints, for each dataset and parameter,
the median difference from the manual measurements (manuscript/code/Figure N) for the R version
and for this one, then the medians of all files analysed by both versions.

    python tools/validate_manuscript.py [--datasets GP rat] [--workers 8]

Takes about a minute. SD2, negative dV/dt max and RR differ from R on purpose: see CHANGELOG.md.
"""

from __future__ import annotations

import argparse
import re
import sys
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(ROOT))
MANUSCRIPT = ROOT / "manuscript"

# Dataset -> number of the figure folder holding its manual measurements
FIGURES = {"mouse_nodal": 3, "human_atrial": 4, "rat": 5, "GP": 6, "hiPSC-CMs": 7}
PARAMETERS = [
    "Ediast (mV)", "Peak (mV)", "APA (mV)", "dV/dt max (V/s)", "Negative dV/dt max (V/s)",
    "RR (ms)", "APD 20 (ms)", "APD 50 (ms)", "APD 90 (ms)", "SD1 (ms)", "SD2 (ms)",
]


def analyse(path: Path) -> dict:
    from bapta import analysis, io
    from bapta.config import AnalysisConfig

    dataset, folder = path.parts[-3:-1]
    spontaneous = dataset == "mouse_nodal"
    config = AnalysisConfig(
        recording_mode="spontaneous" if spontaneous else "paced", apd_values=(10, 20, 50, 70, 90))
    try:
        if spontaneous:
            recording = io.load_spontaneous_recording(path, folder, config)
            result = analysis.analyze_spontaneous_recording(recording, config)
        else:
            recording = io.load_paced_recording(path, folder, config)
            result = analysis.analyze_paced_recording(recording, config)
    except ValueError as exc:
        return {"dataset": dataset, "error": f"{folder}/{path.name}: {exc}"}
    return {**result.summary, "dataset": dataset, "Folder": folder}


def _standard_names(df: pd.DataFrame) -> pd.DataFrame:
    """Give R and manual tables the column names of this version."""
    names = {"MDP (mV)": "Ediast (mV)", "SD1": "SD1 (ms)", "SD2": "SD2 (ms)"}
    return df.rename(columns=lambda c: names.get(c, c.replace("max y", "max")))


def _read_manual(dataset: str) -> pd.DataFrame:
    path = MANUSCRIPT / "code" / f"Figure {FIGURES[dataset]}" / "All Mean Values Manual.csv"
    df = _standard_names(pd.read_csv(path, dtype={"File Name": str}, encoding="utf-8-sig"))
    df["File Name"] = df["File Name"].str.strip()
    return df


def _by_file(df: pd.DataFrame) -> pd.DataFrame:
    """Index by file name, leaving out names used in more than one folder."""
    return df.drop_duplicates("File Name", keep=False).set_index("File Name")


def report(dataset: str, ours: pd.DataFrame) -> None:
    r_path = MANUSCRIPT / "outputs" / dataset / "analyses" / "Combined Mean Values_wide.csv"
    r = _standard_names(pd.read_csv(r_path, dtype={"File Name": str}))
    ours, r, manual = (_by_file(_standard_names(df)) for df in (ours, r, _read_manual(dataset)))
    both = ours.index.intersection(r.index)
    print(f"\n{dataset} ({len(both)} files analysed by both versions)")
    print(f"  {'':26}{'median difference from manual':^34}{'median of all files':^24}")
    print(f"  {'parameter':26}{'files':>8}{'R':>12}{'BAPTA':>12}{'R':>14}{'BAPTA':>12}")
    for name in PARAMETERS:
        if name not in r or name not in ours:
            continue
        cells = f"{'-':>8}{'-':>12}{'-':>12}"
        if name in manual:
            table = pd.concat(
                {"manual": pd.to_numeric(manual[name], errors="coerce"), "r": r[name], "ours": ours[name]},
                axis=1).dropna()
            if len(table):
                error = table[["r", "ours"]].sub(table["manual"], axis=0).abs()
                error = 100 * error.div(table["manual"].abs(), axis=0).median()
                cells = f"{len(table):>8}{error['r']:>11.1f}%{error['ours']:>11.1f}%"
        medians = r.loc[both, name].median(), ours.loc[both, name].median()
        print(f"  {name:26}{cells}{medians[0]:>14.4g}{medians[1]:>12.4g}")


def main() -> None:
    parser = argparse.ArgumentParser(description=re.split(r"\n", __doc__)[0])
    parser.add_argument("--datasets", nargs="+", choices=list(FIGURES), default=list(FIGURES))
    parser.add_argument("--workers", type=int, default=8)
    args = parser.parse_args()

    files = [p for d in args.datasets for p in (MANUSCRIPT / "raw_data" / d).glob("*/*.abf")]
    if not files:
        sys.exit(f"No recordings found in {MANUSCRIPT / 'raw_data'}")
    files.sort(key=lambda p: p.stat().st_size, reverse=True)  # large files first: even load
    with ProcessPoolExecutor(args.workers) as pool:
        rows = pd.DataFrame(pool.map(analyse, files, chunksize=2))

    errors = rows["error"].dropna() if "error" in rows else []
    print(f"{len(rows) - len(errors)} of {len(rows)} recordings analysed")
    for error in errors:
        print(f"  not analysed: {error}")
    for dataset in args.datasets:
        done = rows[(rows["dataset"] == dataset) & rows["Folder"].notna()]
        # Paced files have Ediast and spontaneous ones MDP: drop the one this dataset lacks
        report(dataset, done.dropna(axis=1, how="all"))


if __name__ == "__main__":
    main()
