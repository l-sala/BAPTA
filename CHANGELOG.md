# Changelog

All notable changes to BAPTA are documented here.

## [2.1.0] — 2026-12-23

Merges the best of a separately corrected Python port (`l-sala/pyBAPTA`) into v2.0, after comparing both with the R results and the manual measurements on the 693 manuscript recordings.

### Fixed
- **SD1/SD2 no longer pair beats across a missing one.** When a sweep had no AP, the beats before and after it were treated as consecutive. Only adjacent sweeps now form a pair, and a recording whose BVR window is interrupted is marked for review. Four hiPSC-CM recordings change:

  | Recording | Pairs | SD1 (ms) | SD2 (ms) |
  |---|---|---|---|
  | `21728019` | 30 → 24 | 23.30 → 22.54 | 23.76 → 20.62 |
  | `21728026` | 30 → 15 | 26.54 → 47.33 | 48.14 → 47.56 |
  | `21728027` | 30 → 0 | 2.24 → blank | 2.05 → blank |
  | `21621061` | 30 → 25 | 32.99 → 28.80 | 29.15 → 23.90 |

- **CSV/TXT files with a decimal comma** (`0,0002;-80,1`, the default export in many European locales) are now read, with semicolon, tab or space as separator. The layout is chosen only if every one of the first 50 rows fits it.
- **CSV/TXT rows with missing values** in the middle of a recording were silently removed, shifting all later samples in time. They now raise an error naming the first row. Incomplete rows at the end (sweeps of unequal length) are still dropped.
- **CSV/TXT time columns** must increase on every row. Repeated or decreasing times used to be accepted.
- **CSV/TXT headers that are not UTF-8** (e.g. `µ` saved by older Windows software) no longer stop the import.
- **Combined and aligned representative traces** were cut to the shortest recording of the condition. They now span the longest one, and shorter traces are blank after their end.

### Added
- `tools/validate_manuscript.py`: re-analyses all manuscript recordings in about a minute and compares them with the manual measurements and the R results.
- Tests for the points above, and a GitHub Actions workflow that runs the test suite.

### Changed
- `README.docx` still described the R version. It is now the Word version of `README.md`, and the R manual has moved unchanged to `legacy_R/README.docx`.

### Validation
Median difference from the manual measurements (`manuscript/code/Figure N/All Mean Values Manual.csv`), R version → this version. 692 of 693 recordings are analysed; `21504010` has only 3 sweeps.

| Dataset (files measured by hand) | Ediast | APA | dV/dt max | APD50 | APD90 |
|---|---|---|---|---|---|
| Mouse nodal (24) | 0.8 → 1.0% | 1.7 → 2.0% | 21.7 → 21.0% | 2.3 → 1.3% | 1.8 → 2.1% |
| Human atrial (21) | 0.7 → 0.6% | 0.8 → 0.4% | 4.6 → 1.9% | 1.4 → 0.9% | 2.8 → 1.6% |
| Rat (328–331) | 0.4 → 0.3% | 0.7 → 0.7% | 2.3 → 2.9% | 2.7 → 2.8% | 2.5 → 2.5% |
| Guinea pig (84) | 0.2 → 0.3% | – | 8.5 → 7.5% | 5.9 → 5.8% | 5.2 → 4.7% |
| hiPSC-CMs (38) | 0.3 → 0.7% | 0.2 → 0.4% | 5.5 → 6.7% | 1.0 → 1.6% | 1.2 → 1.8% |

- **`-dV/dt max`:** manual values exist only for hiPSC-CMs, where the median difference falls from 667% (R measured the stimulus) to 5.2%.
- **Mouse nodal `-dV/dt max`** is about -2.5 V/s, against -9.2 V/s in R. The R value is mostly recording noise: at 20 kHz the unsmoothed derivative already reaches about -6 V/s during quiet diastole. With 1, 2 and 4 ms smoothing the repolarization gives -2.4, -2.1 and -2.0 V/s.
- **Kept from v2.0:** stimulus detection, steady-state selection, interpolated APDs and smoothed `-dV/dt max`. On the same sweeps the two versions agree for nearly all recordings, except for nodal and some guinea pig `-dV/dt max`.

## [2.0.0] — 2026-12-16

Major overhaul aligning BAPTA with the lab's current software tools (`ECC`, `CultureMeter`, `AUTOMEA`, and `themes` / `LS theme`). The original 2023 R Shiny codebase is preserved unchanged in `legacy_R/` for manuscript reproducibility.

### Scientific & Numerical Fixes (Breaking changes vs v1.0)
- **Fixed `SD2` (Long-Term Variability) double-division bug:** v1.0 divided by `N * sqrt(2)` twice (inside and outside the loop in `legacy_R/tools/SD2_Function.R`), shrinking `SD2` by `N * sqrt(2)` (~42.4× for `N = 30`) and inflating `SD1/SD2` by the same factor. v2.0 implements the exact Heijman et al. (2013) formula with a single `K * sqrt(2)` normalization over the exact number of consecutive pairs `K`. **Values for `SD2` and `SD1/SD2` are not directly comparable to v1.0 outputs.**
- **Fixed `-dV/dt_max` stimulus artifact & 50 kHz noise contamination:** Maximum repolarization velocity is now computed strictly inside the AP repolarization window (`peak .. peak + APD90 + 30 ms`), preventing both the falling edge of the square pacing pulse (`-3.6 V/s` instead of `-126.9 V/s` on `demo_data/paced/gp_paced/18d03019.abf`) and late-diastolic glitches / 50 kHz quantization spikes (`-5.4 V/s` instead of `-174 V/s` on `manuscript/raw_data/GP/GP_CTRL_Tyr_0.5Hz/17n30007.abf`) from corrupting `-dV/dt_max`.
- **Fixed ABF v1.x & v2.x stimulus epoch extraction (including long pulses):** Replaced hardcoded binary byte offsets (`2508` / `3598`) with direct `pyabf` DAC epoch inspection (`sweepEpochs` / `sweepC`), fixing missed peaks on ABF v1.6 recordings (`demo_data/paced/rat_paced_1Hz/18711049.abf` now detects `+58.5 mV` instead of `-48.0 mV`) and handling long current-injection steps (> 5 ms, e.g. 14 ms human atrial recordings where the AP peaks before the pulse ends).
- **Fixed paced CSV/TXT import crash:** Resolved undefined stimulus duration errors and added automatic delimiter and header-row detection.
- **Fixed steady-state sweep selection:** The physiological quality filter is now actually applied (instead of dead code) and the `Ediast` polarization quantile is enforced across *all* contiguous beats in each candidate window (not only the first beat).
- **Fixed spontaneous gap-free peak detection and `RR` alignment:** Replaced integer-cast voltage equality matching with `ECC`-derived prominence peak detection (in absolute mV), spurious-peak filtering (25% median-amplitude gate + 40% median-interval double-peak deduplication), smoothed diastolic valley (MDP) detection, and exact 1-to-1 beat-to-`RR` alignment.
- **Sub-sample linear interpolation for APDs and `TTP`:** Adapted directly from `ECC/src/AP_analysis.py` for exact first-crossing timing instead of nearest-sample distance heuristics.

### New Electrophysiological Parameters & QC
- Added **Triangulation (`APD90 - APD30`, ms)** and **Time to Peak (`TTP`, 10% upstroke to peak, ms)**.
- Added per-beat and per-recording **QC flagging** for suspected Phase 2–3 **EADs** (with Phase 1 spike-and-dome exclusion), **incomplete repolarization** (APD90 not reached), depolarized baselines, low APA, and possible stimulus bleed-through into `dV/dt_max`.
- Added per-file `All_Beats/<file>_beats.csv` export containing every beat's parameters, steady-state/BVR membership, and QC flags.

### Interface, Plotting, Reports & Tooling
- **Lab-aligned local web app (`app.py`, `ui/`):** Flat white cards, Tailwind CSS variable palette with single blue accent, light/dark toggle (`localStorage`), inline Lucide icons, zero external CDN requests (works offline), native OS folder chooser (`Choose folder...`), and one-click `BAPTA.command` (macOS) and `BAPTA.bat` (Windows) launchers.
- **Pre-flight check (`Check recordings` → `Start analysis`):** Inspects all recordings before running (format, sampling rate, sweep counts, pacing epochs, mode mismatch detection).
- **Interactive QC review & fast rebuild:** Inspect every recording's diagnostic figures in a keyboard-navigable modal, flag/exclude noisy cells with reviewer notes, and rebuild combined CSVs, summary plots, and reports in seconds without re-reading raw files.
- **CLI parity (`python -m bapta`):** Full CLI (`analyze`, `preflight`, `rebuild`, `report`, `ui`) with **Show command** in the web UI.
- **`LS theme` publication figures:** Vendored `bapta/ls_theme/` (`ls_theme.py` + `ls_tokens.json`) producing boxed-axis, grid-free, CVD-safe diagnostic plots and per-condition summary dotplots (PNG + editable vector PDF).
- **Reproducible A4 PDF (`report.pdf`) and standalone HTML (`run_report.html`) reports** for lab notebooks.
- **Automated `pytest` suite** covering synthetic ground-truth APs, ABF v1/v2 & CSV/TXT loaders, real `demo_data/` integration runs, QC rebuild, and Flask API endpoints.

## [1.0.0] — 2023-11-30
- Original R + Shiny release (now archived in `legacy_R/`).
