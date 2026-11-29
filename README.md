# Early respiratory rate and in-hospital mortality after gastrointestinal surgery

R code for the retrospective cohort study "Early Respiratory Rate and In-Hospital Mortality in Gastrointestinal Surgical Patients With Preserved Mean Oxygen Saturation". The code rebuilds every number, table and figure in the manuscript and its supplemental material from the PhysioNet source files.

## Study in brief

- Data: MIMIC-IV v3.1 (one academic center) and eICU-CRD v2.0 (multicenter), analyzed separately and never pooled.
- Population: adults (first ICU stay) admitted to the ICU after gastrointestinal surgery, alive and still in the ICU at hour 6, with at least 3 hourly values of respiratory rate and SpO2 in ICU hours 0-5 and a mean SpO2 of 94% or higher.
- Exposure: mean of hourly median respiratory rates in ICU hours 0-5, per 5 breaths/min.
- Primary outcome: in-hospital death after the 6-hour landmark.
- Secondary outcomes: death in the index ICU stay; death in the ICU by 72 h or still in the ICU at 72 h; any hourly median SpO2 below 92% in ICU hours 6-23 or in-hospital death by hour 24.
- Models: logistic regression adjusted for age, sex and mean arterial pressure; HC0 robust variance in MIMIC-IV; hospital-clustered variance with a t(G - 1) reference in eICU-CRD.

## Data access

The databases are available to credentialed PhysioNet users who complete the required training and sign the data use agreements:

- MIMIC-IV v3.1: https://doi.org/10.13026/kpb9-mt58
- eICU-CRD v2.0: https://doi.org/10.13026/C2WM1R

This repository contains no patient-level data. Keep the private folder outside the repository.

## Requirements

R 4.3 or later with DBI, duckdb, sandwich, survival, mice, pROC, ggplot2, patchwork, ragg, officer, flextable and jsonlite. The analysis was run with R 4.6.1.

```r
install.packages(c("DBI", "duckdb", "sandwich", "survival", "mice", "pROC", "ggplot2", "patchwork",
                   "ragg", "officer", "flextable", "jsonlite"))
```

## Run

From the repository folder:

```sh
Rscript run_all.R \
  --mimic   /path/to/mimic-iv-3.1 \
  --eicu    /path/to/eicu-crd-2.0 \
  --private /path/to/private_folder \
  --output  results
```

`--mimic` points to the folder that contains `hosp/` and `icu/`; `--eicu` points to the folder with the eICU-CRD csv.gz tables. Add `--reuse` to skip extraction when the private DuckDB files already exist. A full run from the raw files takes about 15-25 minutes on a laptop with 16 GB of memory.

## Files

| File | Content |
|---|---|
| `run_all.R` | Runs the full workflow |
| `sql/mimic.sql`, `sql/eicu.sql` | Cohort, primary and expanded surgical definitions, bedside vital signs, FiO2, oxygen devices and ventilator settings (hours 0-24) |
| `sql/common.sql` | Plausibility limits, hourly medians in hours 0-5, desaturation window |
| `sql/features_mimic.sql`, `sql/features_eicu.sql` | Analysis table, oxygen support, vasopressors, operating room transfers, chronic conditions, laboratory values |
| `R/01_extract.R` | Reads csv.gz files with DuckDB and writes `<private>/<database>.duckdb` |
| `R/02_cohort.R` | 6-hour landmark cohort, exclusions and derived variables |
| `R/03_models.R` | Logistic and modified Poisson models, robust variance, standardized risks, E-values |
| `R/04_analysis.R` | Primary and secondary outcomes, confounding control, sensitivity analyses, effect modification, incremental value (AUROC, likelihood ratio) |
| `R/05_tables.R` | Editable tables (flextable) |
| `R/06_figures.R` | Figures 1-2 and Supplemental Figures S1-S2 (TIFF, LZW, and PNG preview) |
| `R/07_export.R` | Aggregate outputs |

## Outputs (`results/`)

`estimates.csv` (all estimates with deaths/N, 95% CI and P), `baseline_<database>.csv`, `subgroups_<database>.csv`, `standardized_curve_<database>.csv`, `summary.json` (cohort flow and continuation rule), `results.rds`, `tables.docx` and `figures/`. All outputs are aggregate.

## Continuation rule

Analyses beyond the primary model run only when the primary odds ratio has a lower 95% confidence limit above 1 in both databases; otherwise the run stops after writing the primary estimates.

## Reporting

STROBE and RECORD.

## License

MIT (see `LICENSE`).
