# 00_config.R - settings shared by every stage. Each script sources this first.
# Run from the project root: open agt4080_reta_r.Rproj in RStudio, or `Rscript R/<script>.R`.

if (!file.exists(file.path("R", "00_config.R"))) {
  stop("Working directory must be the project root (open agt4080_reta_r.Rproj).")
}

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(readr)
})

paths <- list(
  raw       = "data/raw",        # read-only source GeoPackages, never written
  processed = "data/processed",
  models    = "outputs/models",
  metrics   = "outputs/metrics",
  figures   = "outputs/figures"
)
for (p in paths[-1]) dir.create(p, recursive = TRUE, showWarnings = FALSE)

site      <- "f1516"   # Olds College Smart Farm, Field 15-16
crs_utm   <- 32611     # WGS 84 / UTM zone 11N (metres); all distances use this
seed      <- 42
n_threads <- 4

label_col <- "Error.Type"
classes   <- c("clean", "operational_error", "local_outlier")

# Raw Error.Type -> model class. "Global" (yield only, 26 points) merges into
# local_outlier: 24 of the 26 also carry the local-outlier flag (error_flag 640).
label_map <- c(
  "Clean"             = "clean",
  "Operational Error" = "operational_error",
  "Local Outlier"     = "local_outlier",
  "Local"             = "local_outlier",
  "Global"            = "local_outlier"
)

# Per survey: source file, year, and the measured columns to keep (new_name = raw name).
# Every other column is dropped on import (see drop_reason() in utils.R).
surveys <- list(
  em38 = list(
    file  = "EM38_corrected_annotation.gpkg",
    layer = "corrected_annotation",
    year  = 2022,   # crop season; surveyed 8 Oct 2021 (post-harvest) per LocalDate
    surveyed = "2021-10-08",
    keep  = c(ec_shallow = "EC_Shallow", ec_deep = "EC_Deep",
              height = "Height", heading_logged = "Heading"),
    time  = list(col = "LocalDate", format = "%Y%m%d_%H%M%S"),
    values       = c("ec_shallow", "ec_deep"),   # main measurements: neighbour/rolling stats
    features_raw = c("ec_shallow", "ec_deep")    # height left out (meaning unconfirmed)
  ),
  veris = list(
    file  = "Manual_Veris_V2.1_corrected_annotation.gpkg",
    layer = "corrected_annotation",
    year  = 2022,
    keep  = c(ec_sh = "EC.SH", ec_dp = "EC.DP", ec_ratio = "EC.Ratio",
              red = "Red", ir = "IR", altitude = "Altitude",
              slope = "Slope", curve = "Curve", temp = "Temp", speed_mph = "Speed"),
    time  = NULL,
    values       = c("ec_sh", "ec_dp"),
    features_raw = c("ec_sh", "ec_dp", "ec_ratio", "red", "ir", "altitude",
                     "slope", "curve", "temp", "speed_mph")
  ),
  yield = list(
    file  = "Yield_1516_annotation.gpkg",
    layer = "annotation_1516_2__corrected_annotation",
    year  = 2022,
    keep  = c(yld_vol_dry = "Yld_Vol_Dr", yld_mass_dry = "Yld_Mass_D",
              moisture = "Moisture__", crop_flow_v = "Crop_Flw_V",
              speed_mph = "Speed_mph_", swath_width_ft = "Swth_Wdth_",
              y_offset_ft = "Y_Offset_f", elevation_ft = "Elevation_",
              prod_ac_h = "Prod_ac_h_", track_deg = "Track_deg_",
              distance_ft = "Distance_f", pass_num = "Pass_Num",
              survey_date = "Date"),
    time  = NULL,
    values       = c("yld_vol_dry"),
    features_raw = c("yld_vol_dry", "yld_mass_dry", "moisture", "crop_flow_v",
                     "speed_mph", "swath_width_ft", "y_offset_ft", "elevation_ft",
                     "prod_ac_h", "distance_ft")   # track_deg, pass_num, date: not features
  )
)

# A second field with no expert labels (10_apply_steckler.R). The Field 15-16 yield models are
# applied to it as they are, so it is described, not scored. Same columns as surveys$yield$keep.
steckler <- list(
  file  = "Steckler_2023_SHP.zip",                               # raw shapefile, zipped
  shp   = "Steckler_2023_SHP/Steckler_2023_Harvest_SHP.shp",
  year  = 2023,
  model = "yield",   # which Field 15-16 models to apply
  thin  = 5          # logged 5 times a second with each reading repeated 5 times: keep every
                     # 5th row, so points are 1 a second like Field 15-16
)

# Feature settings (02_features.R). Distances in metres, EPSG:32611.
feat <- list(
  nb_radii   = c(10, 25),  # neighbourhood radii; the largest also sets the split buffer
  roll_k     = 11,         # rolling window along the track (point +/- 5)
  jump_m     = 25,         # a step longer than this starts a new segment
  gap_s      = 10,         # EM38: a time gap longer than this starts a new segment
  turn_deg   = 60,         # heading change that counts as turning ...
  turn_win_m = 15          # ... measured over this distance either side of the point
)

# Spatial cross-validation (03_split.R)
split <- list(
  block_m  = 100,                 # square blocks on a grid aligned to 100 m UTM lines
  k_outer  = 5,                   # outer folds: test sets for the final scores
  k_inner  = 3,                   # inner folds: tuning, inside each outer training set
  buffer_m = max(feat$nb_radii),  # training points this close to test blocks are dropped
  n_tries  = 5000                 # random block assignments tried; most balanced kept
)

# Column names that must never reach processed data (operator names, machine serials)
pii_pattern <- "operator|driver|serial|vin|user|owner|grower|client|machine|device|name"

# File stem, e.g. stem("veris") -> "f1516_veris_2022"
stem <- function(key) sprintf("%s_%s_%d", site, key, surveys[[key]]$year)

# Stem for files that cover all surveys, e.g. "f1516_2022"
stem_all <- paste(c(site, sort(unique(vapply(surveys, `[[`, numeric(1), "year")))), collapse = "_")
