# RETA in R: Random Forest vs XGBoost for labelling errors in precision-agriculture data

AGT 4080 final project, Olds College of Agriculture & Technology (Fall 2026).
Author: Zachary Komarnisky. Instructor: Dr. Tahmid Huq Easher.

Every point in three surveys of Field 15-16 at the Olds College Smart Farm (EM38 soil EC,
Veris 3100 soil EC, yield monitor, 2022 season) has an expert label: clean, operational
error or local outlier. This project trains Random Forest (`ranger`) and XGBoost
(`xgboost`) to reproduce those labels, on the same features and the same spatial splits,
and compares them.

## Data

The data belong to the Olds College Centre for Innovation (OCCI) and are **not** in this
repository. Only the R code is published. To run the pipeline, put the three labelled
GeoPackages and the zipped Steckler 2023 shapefile in `data/raw/` (file names are set in `R/00_config.R`). `data/raw/` is
read-only: `01_import_clean.R` checks the MD5 of every raw file before and after import.

## Requirements

R 4.6 or later, with: `sf`, `dplyr`, `readr`, `tidyr`, `ranger`, `xgboost`, `ggplot2`,
`patchwork`, `scales`, `ragg`, `systemfonts`, `viridisLite`, `jsonlite`. Charts use the
Carlito font if installed (`sudo apt install fonts-crosextra-carlito`).

## Running

Open `agt4080_reta_r.Rproj` in RStudio (or `cd` to this folder) and run the scripts in order:

| Script | What it does |
|---|---|
| `R/01_import_clean.R` | Read the GeoPackages, reproject to EPSG:32611, drop identifying columns, write clean copies |
| `R/02_features.R` | Track, neighbour (10 / 25 m), along-track window, survey-rank and edge features for every point |
| `R/03_split.R` | 100 m spatial blocks in 5 folds with a 25 m buffer; leave-one-sensor-out splits |
| `R/04_train_rf.R` | Random Forest, nested spatial cross-validation (12 settings) |
| `R/05_train_xgb.R` | XGBoost, same splits and the same tuning budget |
| `R/06_evaluate_compare.R` | Precision, recall, F1, confusion matrices; McNemar and Wilcoxon tests |
| `R/07_check_elevation.R` | Refit without elevation, to check it is not standing in for location |
| `R/08_presentation_figures.R` | Charts and numbers for the class presentation |
| `R/10_apply_steckler.R` | Apply the Field 15-16 yield models to the unlabelled Steckler 2023 harvest (described, not scored) |
| `R/09_report_figures.R` | Figures, tables and numbers for the technical report (run after 10) |

```
Rscript R/01_import_clean.R
Rscript R/02_features.R
Rscript R/03_split.R
Rscript R/04_train_rf.R          # or: Rscript R/04_train_rf.R em38 loso
Rscript R/05_train_xgb.R
Rscript R/06_evaluate_compare.R
Rscript R/07_check_elevation.R
Rscript R/08_presentation_figures.R
Rscript R/10_apply_steckler.R
Rscript R/09_report_figures.R
```

Training (04, 05) takes a few hours on a laptop. Settings shared by all scripts (paths,
seed 42, class names, survey columns) are in `R/00_config.R`; model settings are in
`R/learners.R`. Shared functions are in `R/utils.R` (data), `R/utils_features.R` (features, used by 02 and 10),
`R/utils_train.R` (training)
and `R/utils_figures.R` (chart style and the charts used by both 08 and 09).

## Outputs

Written to `data/processed/` and `outputs/` (both ignored by git). File names are lowercase
with site and year, e.g. `outputs/metrics/f1516_yield_2022_rf_predictions.csv`. All metrics
and predictions are saved as CSV; trained models as `.rds`.

## Licence

Code: MIT (see `LICENSE`). Data: OCCI, not redistributed.
