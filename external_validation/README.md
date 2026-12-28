# External validation of the osmoAutoML urine osmolality models

This folder holds the external validation code for our four published osmoAutoML models (A to D).
Model C is the primary model.
The reference method is freezing-point osmometry.
The models are compared mainly with the conductivity-based osmolality of the analyzer.
The models are scored without retraining.

## What is not in this repository

* Patient data and sample-level results.
* The model objects (MOJO files) and the development data.
* The sample-specific rules (`config_local.R`).

The code cannot be run end to end without these files.

## Requirements

Versions come from the analysis computer (Windows).

| Software | Version |
|---|---|
| R | 4.5.3 |
| h2o (R package) | 3.44.0.3 |
| mcr | 1.3.3.1 |
| Java (Temurin JDK) | 17.0.20.1 |
| Python | 3.12.10 |

R packages: dplyr 1.2.1, tidyr 1.3.2, stringr 1.6.0, purrr 1.2.2, tibble 3.3.1, readr 2.2.0, readxl 1.4.5, writexl 1.5.4, ggplot2 4.0.2, patchwork 1.3.2, stringi 1.8.7, tidyverse 2.0.0.

Python packages: matplotlib 3.11.2, numpy 2.5.3, pandas 3.0.6, statsmodels 0.15.0, python-docx 1.2.0, openpyxl 3.1.5.

The figure script also imports `figure_style` 1.0.0.
This is a local styling package.
It is not part of this repository.
`src/09_manuscript_figures.py` does not run without it.

## How to run

1. Put the input files in place (see below).
2. Copy `config_local.example.R` to `config_local.R` and edit it, if you need sample-specific rules.
3. Set `JAVA_HOME` to a Java 17 installation.
4. If `python` is not the right interpreter, set the environment variable `OSMO_PYTHON`.
5. Run from this folder:

```
Rscript src/run_all.R
```

The run stops at the first failing step.

Without `config_local.R`, all sample-specific rules are empty.
Discrepant duplicate sample numbers are then excluded.
No demographic values are filled in.
A creatinine entry that is not a strip category stays missing.
The first-submission reproduction check needs `LEGACY_EXCLUDE_IDS` and stops without it.
Results from the original data therefore differ from the published ones without this file.

## Scripts

| File | Task |
|---|---|
| `src/00_config.R` | Paths, constants and study switches |
| `src/01_prepare_data.R` | Reads the source file, applies eligibility and category mapping |
| `src/02_integrity_checks.R` | Checks the MOJO models against known outputs |
| `src/02b_dev_performance.R` | Performance on the development test set |
| `src/03_score.R` | Scores the models |
| `src/04_performance.R` | Performance and agreement |
| `src/05_additional.R` | Additional analyses |
| `src/05b_recalibration_coefficients.py` | Recalibration intercept and slope on all samples |
| `src/05c_recalibrated_classification.R` | Dilute and concentrated urine after recalibration |
| `src/06_figures.R` | Figures |
| `src/07_report.py` | HTML report |
| `src/08_manuscript_tables.py` | Manuscript tables |
| `src/09_manuscript_figures.py` | Manuscript figures |

## Expected input

Paths are set in `src/00_config.R`.

* `data/raw/`: one Excel workbook. The first sheet is used. Row 1 holds group labels, row 2 holds headers, and data start in row 3. There is one row per urine sample. Columns are read by position (`RAW_COLS` in `src/fn_data.R`). They cover the sample number, age, sex, department, clinical notes, strip results and reflectance values, pH, specific gravity, analyzer osmolality, reference osmolality and central laboratory results. The headers are Turkish and are checked at run time.
* `data/dev/`: development training and test sets (RDS).
* `data/legacy/`: input, predictions and cohort list of the first submission (used for integrity checks).
* `data/lis/`: optional supplement. A template is created if it is missing.
* `models/mojo/`: the four MOJO files named in `MODELS` in `src/00_config.R`.

## Reproducibility

* The random seed is 20260923 (`SEED` in `src/00_config.R`).
* Confidence intervals use 2000 bootstrap resamples (`N_BOOT` in `src/00_config.R`). The resampling code is in `src/fn_metrics.R`.
* `src/09_manuscript_figures.py` sets the same seed itself. It uses 500 resamples for the calibration curve bands (`N_BOOT_CURVE`).
