![](READMEimgs/20220908_AP_logo.jpg)

# Batch Action Potential Analyzer (BAPTA) v2.0

**Luca Sala and Vladislav Leonov**

---

BAPTA automates batch analysis of **paced (triggered)** and **spontaneous (gap-free)** cardiac action potentials (APs) recorded by patch-clamp electrophysiology from adult, neonatal, nodal, and hiPSC-derived cardiomyocytes.

BAPTA v2.0 is built in Python with the same local web interface, pre-flight validation, `LS theme` publication figures, interactive QC review, and reproducible A4 PDF/HTML reports shared across the lab's software suite (`ECC`, `CultureMeter`, `AUTOMEA`). The original 2023 R Shiny release is preserved in [`legacy_R/`](legacy_R/) for manuscript reproducibility.

**Formats:** Native Axon Binary Files (**.abf** v1 and v2) plus **.csv** and **.txt** files. Open-source under **GPL v3.0**.

---

## Extracted Parameters

| Parameter | Column | Unit | Description |
|---|---|---|---|
| Action Potential Duration | `APD 5` … `APD 95` | ms | Sub-sample linearly interpolated duration from peak to X% repolarization (`APD 90` always included) |
| Triangulation | `Triangulation (ms)` | ms | `APD90 - APD30`, repolarization shape / proarrhythmia marker |
| Resting Membrane Potential | `Ediast (mV)` | mV | Pre-stimulus diastolic baseline (**paced**) |
| Maximum Diastolic Potential | `MDP (mV)` | mV | Most negative diastolic potential between consecutive APs (**spontaneous**) |
| AP Peak | `Peak (mV)` | mV | Maximum overshoot voltage post-stimulus |
| AP Amplitude | `APA (mV)` | mV | `Peak - Ediast` (or `Peak - MDP`) |
| Maximum Upstroke Velocity | `dV/dt max (V/s)` | V/s | Peak Phase 0 depolarization rate strictly between stimulus end and AP peak |
| Maximum Repolarization Velocity | `Negative dV/dt max (V/s)` | V/s | Peak Phase 3 repolarization rate strictly post-peak |
| Time to Peak | `TTP (ms)` | ms | Upstroke duration from 10% depolarization crossing to peak |
| Cycle Length & Rate | `RR (ms)`, `Frequency (Hz)` | ms, Hz | Peak-to-peak interval and firing rate (**spontaneous**) |
| Short-Term Variability | `SD1 (ms)` | ms | Beat-to-beat Poincaré variability of `APD90` (Heijman et al., 2013) |
| Long-Term Variability | `SD2 (ms)` | ms | Longitudinal Poincaré dispersion of `APD90` (fixed single normalization in v2.0; see [`CHANGELOG.md`](CHANGELOG.md)) |
| Automated QC Flags | `QC_Flags` | — | Flags suspected Phase 2–3 EADs, incomplete repolarization, depolarized baseline, low APA, or high `dV/dt` stimulus bleed-through |

![AP Parameters](READMEimgs/AP_Parameters-Intro.png)

---

## Quick Start

### Double-Click Launch (Recommended)

- **macOS:** Double-click `BAPTA.command`
- **Windows:** Double-click `BAPTA.bat`

On first launch, the launcher automatically finds Python 3 (or creates a local `.venv` and installs `requirements.txt`) and opens the local web app in your browser at `http://127.0.0.1:8766`.

### Manual Setup (Python 3.10+)

```bash
git clone https://github.com/l-sala/BAPTA.git
cd BAPTA
pip install -r requirements.txt
```

Launch the local web interface:

```bash
python app.py
# or:
python -m bapta ui
```

---

## Command-Line Interface (CLI)

Every analysis run in the web interface has an exact reproducible CLI equivalent shown via **Show command**:

```bash
# 1. Pre-flight check before compute
python -m bapta preflight --data demo_data/paced --mode paced

# 2. Run paced batch analysis
python -m bapta analyze --data demo_data/paced --output results/demo_paced --mode paced --apds 10,30,50,70,90

# 3. Run spontaneous (gap-free) batch analysis
python -m bapta analyze --data demo_data/spontaneous --output results/demo_spont --mode spontaneous --min-peak-height -10 --min-prominence 20

# 4. Rebuild combined CSVs, LS-theme summary plots, and reports after manual QC exclusions
python -m bapta rebuild results/demo_paced
```

---

## Data Organization & File Formats

### Folder Structure

Organize recordings into condition subfolders under a parent folder (or select a single condition folder directly):

```
my_experiment/
├── GP_CTR_1Hz/
│   ├── cell01.abf
│   └── cell02.abf
└── GP_DRUG_1Hz/
    ├── cell03.abf
    └── cell04.abf
```

Underscore-separated tokens (`Species_Condition_Frequency`) are automatically parsed into `Condition 1`, `Condition 2`, ... columns in `Combined Mean Values_wide.csv` and tidy `Combined Mean Values.csv`. Unequal token counts across folders are padded cleanly.

### CSV / TXT Format

Delimiters (`,`, `;`, tab, whitespace), decimal marks (`.` or `,`) and an optional header row are detected automatically:

- **Spontaneous (gap-free):** 2 columns — `Time (s or ms)`, `Voltage (mV)`
- **Paced:** ≥ 2 columns — `Time (s or ms)`, `Sweep 1 (mV)`, `Sweep 2 (mV)`, ...

Time must increase on every row. Incomplete rows at the end of the file are dropped; missing values elsewhere stop the import of that file with a message naming the row. Files with a decimal comma must use `;`, tab or space as delimiter.

---

## Workflow & Quality Control

1. **Choose folder:** Click **Choose folder...** (native Finder / Explorer dialog) or pick a bundled demo dataset (`demo_data/paced` or `demo_data/spontaneous`).
2. **Pre-flight (`Check recordings`):** Validates readability, sampling rate, sweep counts, stimulus epochs (`pyabf` `sweepEpochs`/`sweepC`), and flags mode mismatches before computing.
3. **Analyze (`Start analysis`):** Runs in the background with live progress, ETA, and clean cancellation. Every run writes to its own timestamped directory under `results/run_YYYY-MM-DD_HHMMSS/` so earlier runs are never overwritten.
4. **QC review & rebuild:** Open any cell row to inspect its 4-panel `AP parameters & dV/dt`, `Steady-state selection`, `APD values`, and `Poincaré BVR` figures (arrow keys navigate cells). Exclude noisy or arrhythmic cells with an optional note, then click **Rebuild tables & report** to regenerate combined CSVs, `LS theme` vector plots, `run_report.html`, and `report.pdf` in seconds.

---

## Output Structure

```
results/run_YYYY-MM-DD_HHMMSS/
├── run_info.json                 # Exact settings, timing, software version, CLI command
├── qc_state.json                 # Per-recording status, warnings, manual exclusions & notes
├── run_report.html               # Standalone offline HTML report
├── report.pdf                    # A4 portrait lab-notebook PDF report with QC trace grids
├── plots/
│   ├── summary_overview.png/.pdf # Multi-panel LS-theme dotplot (cells + mean + SEM)
│   └── summary_APD90.png/.pdf    # Editable vector PDFs per key parameter
├── img/<condition>/
│   ├── <file>_AP_Parameters.png  # 4-panel AP, upstroke zoom, -dV/dt, dV/dt_max zoom
│   ├── <file>_SS_Selection.png   # APD90 & Ediast time course with SS and BVR windows
│   ├── <file>_APD_Values.png     # Steady-state APDs across selected percentages
│   └── <file>_BVR_APD90.png      # Poincaré plot with SD1, SD2, SD1/SD2
├── analyses/
│   ├── Combined Mean Values_wide.csv
│   ├── Combined Mean Values.csv  # Tidy long format for R / GraphPad / Python stats
│   └── <condition>/
│       ├── <condition> Mean Values.csv
│       ├── <condition> Representatives APs.csv
│       ├── <condition> dV.dt Aligned Representatives APs.csv
│       ├── <condition> dV.dt & Ediast Aligned Representatives APs.csv
│       ├── All_Beats/<file>_beats.csv
│       ├── Ediast/ (or MDP/), Peak/, APA/, dVdt_max/, Negative_dVdt_max/, APD/, RR/
│       └── Representative_Traces/
└── error/                        # Only created if any recording fails (error.csv + trace PNGs)
```

---

## Testing

```bash
pytest -v
```

Tests verify synthetic ground-truth AP waveforms (exact APD interpolation, `TTP`, `Triangulation`, `SD1`/`SD2`, pacing-artifact immunity, EAD vs Phase-1 notch separation, steady-state polarization windowing), ABF v1/v2 and CSV/TXT loaders, real `demo_data/` integration runs, QC rebuild, and web API endpoints.

To compare BAPTA with the manual measurements and the original R results on all 693 manuscript recordings (about a minute, needs `manuscript/`):

```bash
python tools/validate_manuscript.py
```

The latest results are in [`CHANGELOG.md`](CHANGELOG.md).

---

## Legacy R Version

The original R Shiny application (`app.R`, `BAPTA.sh`, `scripts/`, `tools/`, `libraries/`) is archived in [`legacy_R/`](legacy_R/), with its user manual in [`legacy_R/README.docx`](legacy_R/README.docx).

## References

1. Heijman J, Zaza A, Johnson DM, Rudy Y, Peeters RL, Volders PG, Westra RL. Determinants of beat-to-beat variability of repolarization duration in the canine ventricular myocyte: a computational analysis. *PLoS Comput Biol*. 2013;9(8):e1003202.
2. Altomare C, Bartolucci C, Sala L, Bernardi J, Mostacciuolo G, Rocchetti M, Severi S, Zaza A. IKr Impact on Repolarization and Its Variability Assessed by Dynamic Clamp. *Circ Arrhythm Electrophysiol*. 2015;8(5):1265-75.
