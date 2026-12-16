# Changelog

All notable changes to BAPTA are documented here.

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
