# 09_report_figures.R - figures, tables and numbers for the AGT 4080 technical report.
#
# Every figure, table and number in the report is made here, from this project's own outputs
# (stages 01-07). The charts share their style and most of their code with the slides
# (R/utils_figures.R); here they are sized for a 6.5 in text column on a white page, with text
# at 8 to 9 pt. Each table is written as a CSV of already formatted text, one file per table.
#
# Run after 07_check_elevation.R.
# Output (outputs/report): fig_*.png (300 dpi), tab_*.csv and numbers.csv.

source("R/00_config.R")
source("R/utils.R")
source("R/learners.R")        # model settings for the model table
source("R/utils_figures.R")

out_dir <- "outputs/report"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
bg <- "white"
fig_dpi <- 300
save_tab <- function(d, name) {
  write_csv(d, file.path(out_dir, paste0("tab_", name, ".csv")), na = "")
  cat(sprintf("  tab_%s.csv  %d rows\n", name, nrow(d)))
}
n_pct <- function(n, total) sprintf("%s (%.1f)", comma(n), 100 * n / total)
day_range <- function(d) {   # "10 to 13 September 2022"
  d <- range(as.Date(d))
  stopifnot(format(d[1], "%Y-%m") == format(d[2], "%Y-%m"))
  if (d[1] == d[2]) return(format(d[1], "%-d %B %Y"))
  sprintf("%s to %s", format(d[1], "%-d"), format(d[2], "%-d %B %Y"))
}

put_shared_numbers()
put_context_numbers()

# ---------------------------------------------------------------- the data
imp   <- metric_csv("import_summary")
clean <- lapply(setNames(keys, keys), function(k) processed_csv(k, "clean"))
dict  <- metric_csv("feature_dictionary")
fl    <- bind_rows(lapply(keys, function(k) processed_csv(k, "features_loso")))   # shared unit-free features
dates <- c(em38 = day_range(clean$em38$time), veris = "Not recorded in the file",
           yield = day_range(clean$yield$survey_date))
put("em38_date", dates[["em38"]]); put("yield_dates_long", dates[["yield"]])
put("n_na", comma(sum(sapply(clean, function(d) sum(is.na(d))))), "missing values in the clean files")
put("n_dup", comma(sum(imp$duplicate_locations)), "points sharing a location with another point")
put("n_global", comma(sum(clean$yield$label_original == "Global")), "yield points labelled Global, merged into local outlier")
for (k in keys) put(paste0("n_kept_", k), imp$n_kept_cols[imp$survey == k])

drops <- bind_rows(lapply(keys, function(k)
  read_csv(file.path(paths$metrics, paste0(stem(k), "_dropped_columns.csv")), show_col_types = FALSE) |>
    mutate(survey = k, reason = sub(" .*", "", reason))))
for (k in keys) {
  put(paste0("n_drop_", k), sum(drops$survey == k))
  put(paste0("n_leak_", k), sum(drops$survey == k & drops$reason == "leakage"), "columns that hold labels or filter output")
}

# Size on disk of the files this pipeline reads and writes (current file stems only)
cur <- c(vapply(keys, stem, ""), stem_all, "raw_checksums", sprintf("steckler_%s_%d", steckler$model, steckler$year))
size_mb <- function(dir, only_current = TRUE) {
  f <- list.files(dir, recursive = TRUE, full.names = TRUE)
  if (only_current) f <- f[Reduce(`|`, lapply(cur, function(p) startsWith(basename(f), p)))]
  sum(file.size(f)) / 1e6
}
put("size_raw", sprintf("%.0f MB", size_mb(paths$raw, FALSE)))
for (d in c("processed", "metrics", "models")) put(paste0("size_", d), sprintf("%.0f MB", size_mb(paths[[d]])))

# Measured values: the main value of each survey
main_lab <- c(em38 = "EM38 shallow EC", veris = "Veris shallow EC", yield = "Dry yield (bu/ac)")
vstat <- lapply(keys, function(k) {
  v <- clean[[k]][[surveys[[k]]$values[1]]]
  q <- quantile(v, c(0, 0.25, 0.5, 0.75, 1))
  dp <- if (k == "yield") 0 else 1
  f <- function(x) formatC(x, format = "f", digits = dp, big.mark = ",")
  list(med = sprintf("%s (%s to %s)", f(q[3]), f(q[2]), f(q[4])), rng = sprintf("%s to %s", f(q[1]), f(q[5])))
})
names(vstat) <- keys
yv <- clean$yield$yld_vol_dry
yq <- quantile(yv, c(0.01, 0.99))
put("yield_q99", sprintf("%.0f", yq[2])); put("yield_q01", sprintf("%.0f", yq[1]))
put("yield_max", comma(max(yv)))
put("yield_top1_err", sprintf("%.0f%%", 100 * mean(clean$yield$label[yv > yq[2]] != "clean")),
    "share of the highest 1% of yield values labelled as errors")
put("yield_bot1_err", sprintf("%.0f%%", 100 * mean(clean$yield$label[yv < yq[1]] != "clean")),
    "share of the lowest 1% of yield values labelled as errors")
for (cl in classes) put(paste0("yield_med_", cl), sprintf("%.0f", median(yv[clean$yield$label == cl])))

# Exploratory numbers by survey and label
eda_n <- fl |> group_by(survey, label) |>
  summarise(edge20 = mean(dist_edge_m <= 20), z3 = mean(abs(value_nb10_z) > 3),
            turn = mean(turning), .groups = "drop")
for (i in seq_len(nrow(eda_n))) {
  s <- paste(eda_n$survey[i], eda_n$label[i], sep = "_")
  put(paste0("edge20_", s), sprintf("%.0f%%", 100 * eda_n$edge20[i]), "share within 20 m of the field edge")
  put(paste0("z3_", s), sprintf("%.0f%%", 100 * eda_n$z3[i]), "share with |neighbour z (10 m)| > 3")
  put(paste0("turn_", s), sprintf("%.0f%%", 100 * eda_n$turn[i]), "share on a turn")
}

# Ranges and shares quoted in the text
ms_all <- metric_csv("metrics_summary")
sd_w <- ms_all$fold_f1_sd[ms_all$task != "loso"]
put("f1sd_range", sprintf("%s to %s", d3(min(sd_w)), d3(max(sd_w))), "fold SD of macro F1, three surveys")
put("acc_range", sprintf("%s to %s", d3(min(ms_all$accuracy)), d3(max(ms_all$accuracy))))
put("pct_err_total", pct1(100 * sum(imp$operational_error + imp$local_outlier) / sum(imp$n_points)))
loc <- 100 * imp$local_outlier / imp$n_points
put("pct_local_range", sprintf("%.1f to %.1f%%", min(loc), max(loc)), "local outlier share of each survey")
lo_md <- loso_vs_within() |> group_by(sensor) |> summarise(d = mean(drop), .groups = "drop")
put("loso_most_drop", lab_task[[lo_md$sensor[which.max(lo_md$d)]]], "test sensor with the largest mean fall")
survey_txt <- c(em38 = "the EM38 survey", veris = "the Veris survey", yield = "the yield survey")
put("loso_least_drop_txt", survey_txt[[lo_md$sensor[which.min(lo_md$d)]]], "running-text form")
put("loso_most_drop_txt", survey_txt[[lo_md$sensor[which.max(lo_md$d)]]], "running-text form")
err <- clean$yield$label != "clean"
put("yield_err_inrange", sprintf("%.0f%%", 100 * mean(yv[err] >= yq[1] & yv[err] <= yq[2])),
    "share of yield error points inside the 1st to 99th percentile of all yield values")
put("n_dict", nrow(dict), "rows in the feature dictionary")

cat("Figures:\n")
# ---------------------------------------------------------------- figure: the three surveys (study area)
save_fig(plot_surveys(base = 9, legend = "top", pt = 0.5, key_size = 2.2, bar_size = 2.8), "surveys", 6.5, 3.55)

# ---------------------------------------------------------------- figure: spatial folds
save_fig(plot_folds(base = 9, pt = 0.55, label_size = 2.9, key_size = 2.2, bar_size = 2.8), "folds", 6.5, 4.6)

# ---------------------------------------------------------------- figure: three features by expert label
# Boxes: 25th to 75th percentile with the median; whiskers: 5th to 95th percentile.
eda_feats <- c(value_nb10_z = "Neighbour z-score, 10 m\n(absolute value)",
               dist_edge_m  = "Distance to field\nedge (m)",
               turn_angle_w = "Heading change, 15 m\neither side (degrees)")
eda <- fl |> mutate(value_nb10_z = abs(value_nb10_z)) |>
  select(survey, label, all_of(names(eda_feats))) |>
  pivot_longer(-c(survey, label), names_to = "feature") |>
  group_by(survey, label, feature) |>
  summarise(q05 = quantile(value, 0.05), q25 = quantile(value, 0.25), q50 = median(value),
            q75 = quantile(value, 0.75), q95 = quantile(value, 0.95), .groups = "drop") |>
  mutate(srv = factor(lab_task[survey], lab_task[keys]), feature = factor(eda_feats[feature], eda_feats),
         cl = factor(lab_class[label], rev(lab_class)))
p <- ggplot(eda, aes(y = cl, fill = cl)) +
  geom_boxplot(aes(xmin = q05, xlower = q25, xmiddle = q50, xupper = q75, xmax = q95),
               stat = "identity", orientation = "y", width = 0.62, colour = ink, linewidth = 0.3) +
  facet_grid(srv ~ feature, scales = "free_x") +
  scale_fill_manual(values = setNames(col_class, lab_class), guide = "none") +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.04))) +
  labs(x = NULL, y = NULL) +
  theme_chart(9) + theme(panel.grid.major.y = element_blank(), strip.text.y = element_text(angle = 0, hjust = 0),
                         panel.spacing.x = unit(1.1, "lines"), panel.spacing.y = unit(0.6, "lines"))
save_fig(p, "features", 6.5, 4.0)

# ---------------------------------------------------------------- figures: results
save_fig(plot_macro_f1(base = 9, pt_fold = 1.7, stroke_fold = 0.55, pt_mean = 3.6, lab_size = 3.1, key_size = 3),
         "macro_f1", 6.5, 3.0)
save_fig(plot_loso(base = 9, pt = 2.6, stroke = 0.8, lw = 0.6, lab_size = 3.0, key_size = 2.6) +
           theme(legend.box = "horizontal"), "loso", 6.5, 2.7)
save_fig(plot_per_class(base = 9, lab_size = 2.7), "per_class", 6.5, 3.4)
save_fig(plot_importance(base = 9, lab_size = 3.0), "importance_groups", 6.5, 3.3)
save_fig(plot_confusion(base = 8.5, lab_size = 3.1, ncol = 2), "confusion_yield", 6.5, 2.7)

st_sum <- file.path(paths$metrics, sprintf("steckler_%s_%d_summary.csv", steckler$model, steckler$year))
st_dates <- with(read_csv(st_sum, col_types = cols(.default = "c")),
                 day_range(as.Date(c(value[key == "date_first"], value[key == "date_last"]))))
cat("Tables:\n")
# ---------------------------------------------------------------- table: data sources
save_tab(tibble::tribble(
  ~Dataset, ~`Data type`, ~Source, ~`Time period`, ~`Geographic coverage`, ~`Key variables`,
  "EM38 soil EC survey", "Secondary, sensor", "OCCI Smart Farm data vault (Geonics EM38)", dates[["em38"]],
  "Field 15-16, Olds College Smart Farm", "Apparent soil EC, shallow and deep",
  "Veris soil EC survey", "Secondary, sensor", "OCCI Smart Farm data vault (Veris 3100)", dates[["veris"]],
  "Field 15-16", "Apparent soil EC, shallow and deep, red and infrared, altitude",
  "Yield monitor data", "Secondary, sensor", "OCCI Smart Farm data vault (GreenStar 3 yield monitor)", dates[["yield"]],
  "Field 15-16", "Dry yield (bu/ac), moisture (%), speed, swath width, elevation",
  "Expert point labels", "Primary, manual annotation", "Labelled in QGIS in earlier work (Komarnisky & Karp, 2026)",
  "Created before this project", "Every point of the three surveys", "Clean, operational error, local outlier",
  "Steckler yield monitor data", "Secondary, sensor", "OCCI (yield monitor, model not recorded)", st_dates,
  "Steckler field, about 126 ha", "Same yield columns as Field 15-16, no expert labels"),
  "data_sources")

# ---------------------------------------------------------------- table: variables
gcount <- function(g) {   # "(EM38 15, Veris 13, yield 13)"
  n <- sapply(keys, function(k) sum(dict$survey == k & dict$group == g))
  sprintf("(EM38 %d, Veris %d, yield %d)", n[["em38"]], n[["veris"]], n[["yield"]])
}
save_tab(tibble::tribble(
  ~Variable, ~Description, ~Unit, ~Type, ~`Analytical role`,
  "Expert label (Error.Type)", sprintf("Clean, operational error or local outlier (%s yield points labelled Global were merged into local outlier)",
                                      nums$n_global$value), "None", "Categorical, 3 classes", "Dependent variable",
  "EM38 readings", "Apparent soil EC, shallow and deep readings", "Not recorded in the file", "Numeric",
  "Independent (EM38 model)",
  "Veris readings", "Apparent soil EC (shallow, deep and their ratio), red, infrared, altitude, the Slope and Curve channels, temperature, speed",
  "EC units not recorded, speed in mph", "Numeric", "Independent (Veris model)",
  "Yield monitor readings", "Dry yield and dry mass, grain moisture, crop flow, speed, swath width, offset, elevation, productivity, distance between logs",
  "bu/ac, %, mph, ft, ac/h", "Numeric", "Independent (yield model)",
  paste("Track geometry and speed", gcount("trajectory")),
  "Step distance, heading change, turning flag, position in the pass, distance to the nearest turn, speed relative to a rolling median",
  "m, degrees, ratio, 0 or 1", "Numeric and binary", "Independent (all models)",
  paste("Neighbour statistics", gcount("neighbour")),
  "Count, median, median absolute deviation (MAD), difference and median-based z-score of each main value within 10 m and 25 m",
  "Count, value units, z", "Numeric", "Independent (all models)",
  paste("Along-track window", gcount("rolling")),
  "Median-based z-score against an 11-point rolling median, and change from the previous and to the next point",
  "z, value units", "Numeric", "Independent (all models)",
  paste("Whole-survey rank", gcount("survey")), "Median-based z-score and percentile rank within the whole survey",
  "z, 0 to 1", "Numeric", "Independent (all models)",
  "Distance to field edge", "Distance from the point to the edge of the surveyed area (concave hull)", "m", "Numeric",
  "Independent (all models)",
  sprintf("Shared unit-free set (%s)", nums$n_feat_shared$value),
  "The features above as ratios, z-scores and ranks, common to all three surveys", "None", "Numeric",
  "Independent (leave-one-sensor-out models)",
  "Easting and northing", "UTM zone 11N coordinates (EPSG:32611)", "m", "Spatial",
  "Spatial blocks and neighbour searches only, not a predictor",
  "Time (EM38), date (yield)", "Time or date each point was logged", "Date and time", "Date/time",
  "EM38 gaps over 10 s start a new track segment",
  "point_id", "Row number of the point in the raw file", "None", "Identifier", "Links predictions to points"),
  "variables")

# ---------------------------------------------------------------- table: model settings
p_ex <- 23   # any feature count: only the min.node.size values are read from the grid here
n_trees <- sub(".*num.trees = (\\d+).*", "\\1", paste(deparse(rf$fit), collapse = " "))
xg <- xgb$grid(p_ex)
lst <- function(x, last = "or") {
  x <- as.character(x)
  if (length(x) == 1) x else paste(paste(head(x, -1), collapse = ", "), last, tail(x, 1))
}
save_tab(tibble::tribble(
  ~Setting, ~`Random Forest`, ~XGBoost,
  "R package", paste("ranger", packageVersion("ranger")), paste("xgboost", packageVersion("xgboost")),
  "Ensemble size", paste(n_trees, "trees"),
  sprintf("%d to %d boosting rounds, tuned (%s)", min(xgb_rounds), max(xgb_rounds), lst(xgb_rounds, "and")),
  sprintf("Tuned settings (%d combinations)", nrow(xg)),
  sprintf("mtry \u221Ap, p/3 or p/2 (p = number of features) and min.node.size %s",
          lst(sort(unique(rf$grid(p_ex)$min.node.size)))),
  sprintf("max_depth %s and min_child_weight %s", lst(sort(unique(xg$max_depth))), lst(sort(unique(xg$min_child_weight)))),
  "Fixed settings", sprintf("Probability forest, seed %d", seed),
  sprintf("Learning rate %s, row and column subsampling %s, histogram trees, seed %d",
          xgb_base$eta, xgb_base$subsample, seed),
  "Class weights", "Balanced, so each class has the same total weight (in leave one sensor out, each survey and class)",
  "Same as Random Forest",
  "Tuning", sprintf("Inner %d-fold spatial cross-validation, highest mean macro F1", split$k_inner), "Same as Random Forest",
  "Final model", "Setting chosen most often across the outer folds, refit on all points", "Same as Random Forest",
  "Feature importance", "Permutation (out-of-bag accuracy loss)", "Gain"),
  "models")

# Settings quoted in the text (from 00_config.R and learners.R)
put("block_m", split$block_m); put("k_outer", split$k_outer); put("k_inner", split$k_inner)
put("buffer_m", split$buffer_m); put("n_tries", comma(split$n_tries)); put("seed", seed)
put("n_settings", nrow(xg)); put("n_trees", n_trees); put("roll_k", feat$roll_k)
put("nb_r1", feat$nb_radii[1]); put("nb_r2", feat$nb_radii[2])

# ---------------------------------------------------------------- table: software
v <- function(...) paste(sapply(c(...), function(p) as.character(packageVersion(p))), collapse = ", ")
# RStudio version: read from its install folder (Linux), since RStudio is not running under Rscript
rs_file <- c("/usr/lib/rstudio/resources/app/VERSION", "/usr/lib/rstudio/version")
rs_file <- rs_file[file.exists(rs_file)]
rstudio <- if (length(rs_file)) sub("\\+.*", "", readLines(rs_file[1], n = 1, warn = FALSE)) else NA_character_
r_ver <- paste(R.version$major, R.version$minor, sep = ".")
save_tab(tibble::tribble(
  ~Software, ~Version, ~`Role in the analysis`,
  "R", r_ver, "All data handling, modelling, tests and figures",
  "RStudio", ifelse(is.na(rstudio), "Not recorded", rstudio), "Project and script editor",
  "sf", v("sf"), "Reads the GeoPackages, reprojects to EPSG:32611, neighbour searches and the field edge",
  "dplyr, tidyr, readr", v("dplyr", "tidyr", "readr"), "Data handling, CSV input and output",
  "ranger", v("ranger"), "Random Forest",
  "xgboost", v("xgboost"), "XGBoost",
  "stats, tools (base R)", r_ver, "McNemar exact test, Wilcoxon signed-rank test, MD5 checksums of the raw files",
  "ggplot2, patchwork", v("ggplot2", "patchwork"), "Figures",
  "scales, viridisLite, ragg, systemfonts", v("scales", "viridisLite", "ragg", "systemfonts"),
  "Colour-blind-safe colour scales, PNG output, fonts",
  "jsonlite", v("jsonlite"), "Reads the results summary of the earlier study",
  "QGIS", "3.28 and 4.0", "Expert labelling in earlier work (Komarnisky & Karp, 2026)"),
  "software")

# ---------------------------------------------------------------- table: descriptive statistics
cl_row <- function(cl) c(sapply(keys, function(k) n_pct(imp[[cl]][imp$survey == k], imp$n_points[imp$survey == k])),
                         n_pct(sum(imp[[cl]]), sum(imp$n_points)))
by_k <- function(f) sapply(keys, f)
save_tab(tibble::as_tibble(rbind(
  c("Survey date", dates[["em38"]], "Not recorded", dates[["yield"]], ""),
  c("Points", by_k(function(k) comma(imp$n_points[imp$survey == k])), comma(sum(imp$n_points))),
  c("Clean, n (%)", cl_row("clean")),
  c("Operational error, n (%)", cl_row("operational_error")),
  c("Local outlier, n (%)", cl_row("local_outlier")),
  c("Median spacing between points (m)", by_k(function(k) sprintf("%.1f", imp$median_step_m[imp$survey == k])), ""),
  c("Columns kept from the raw file", by_k(function(k) imp$n_kept_cols[imp$survey == k]), ""),
  c("Model features", by_k(function(k) sum(dict$survey == k)), paste(nums$n_feat_shared$value, "shared")),
  c("Main measured value", main_lab, ""),
  c("Median (interquartile range)", by_k(function(k) vstat[[k]]$med), ""),
  c("Range", by_k(function(k) vstat[[k]]$rng), ""),
  c("Missing values", by_k(function(k) comma(sum(is.na(clean[[k]])))), nums$n_na$value),
  c("Duplicate locations", by_k(function(k) comma(imp$duplicate_locations[imp$survey == k])), nums$n_dup$value)),
  .name_repair = ~ c("Statistic", "EM38", "Veris", "Yield", "All")), "descriptive")

# ---------------------------------------------------------------- table: RF vs XGBoost
cmp <- metric_csv("rf_vs_xgb")
save_tab(cmp |> transmute(
  Comparison = recode(comparison, `Leave-one-sensor-out` = "Leave one sensor out"),
  `RF macro F1` = d3(rf_macro_f1), `XGBoost macro F1` = d3(xgb_macro_f1),
  Difference = sprintf("%+.3f", diff_xgb_minus_rf),
  `Folds where XGBoost scored higher` = sprintf("%d of %d", folds_xgb_better, folds),
  `Points only RF got right` = ifelse(is.na(only_rf_right), "", comma(only_rf_right)),
  `Points only XGBoost got right` = ifelse(is.na(only_xgb_right), "", comma(only_xgb_right)),
  Test = ifelse(is.na(wilcoxon_p), "McNemar", "Wilcoxon"),
  p = mapply(function(m, w) pval(if (is.na(w)) m else w), mcnemar_p, wilcoxon_p)), "tests")

# ---------------------------------------------------------------- table: performance
ms <- metric_csv("metrics_summary")
task_lab <- c(em38 = "EM38", veris = "Veris", yield = "Yield", loso = "Leave one sensor out")
perf <- ms |> mutate(first = !duplicated(task)) |> transmute(
  Task = ifelse(first, task_lab[task], ""), Model = lab_model[model],
  `Macro F1` = d3(macro_f1), fold = sprintf("%.3f \u00B1 %.3f", fold_f1_mean, fold_f1_sd),
  `Balanced accuracy` = d3(balanced_accuracy), Accuracy = d3(accuracy),
  `Error precision` = d3(error_precision), `Error recall` = d3(error_recall))
names(perf)[names(perf) == "fold"] <- "Fold mean \u00B1 SD"
save_tab(perf, "performance")

# ---------------------------------------------------------------- Steckler (10_apply_steckler.R)
# An unlabelled field, so these describe what the models flag; none of them is a score.
st_file <- function(what) file.path(paths$metrics, sprintf("steckler_%s_%d_%s.csv", steckler$model, steckler$year, what))
if (file.exists(st_file("summary"))) {
  ss <- read_csv(st_file("summary"), col_types = cols(.default = "c"))
  sv <- setNames(ss$value, ss$key)
  pc <- function(k) sprintf("%s%%", sv[[k]])
  put("st_n_raw", comma(as.numeric(sv[["n_raw"]]))); put("st_n", comma(as.numeric(sv[["n_points"]])))
  put("st_area", sprintf("%s ha", sv[["area_ha"]])); put("st_step", sprintf("%s m", sv[["median_step_m"]]))
  put("st_dates", day_range(as.Date(c(sv[["date_first"]], sv[["date_last"]]))))
  put("st_secs", sprintf("%.0f seconds", as.numeric(sv[["secs_features"]]) + as.numeric(sv[["secs_predict"]])))
  for (k in grep("^(pct|edge20|turn|lowconf|agree|opfast|opslow|fast)_", names(sv), value = TRUE)) put(paste0("st_", k), pc(k))
  put("st_fast_mph", sprintf("%.1f mph", as.numeric(sv[["fast_mph"]])))
  bd <- read_csv(st_file("by_day"), show_col_types = FALSE)
  late <- bd$survey_date >= as.Date("2023-09-13")
  put("st_op_early_xgb", sprintf("%.0f to %.0f%%", min(bd$op_xgb_pct[!late]), max(bd$op_xgb_pct[!late])), "9 to 12 September")
  put("st_op_late_xgb", sprintf("%.0f and %.0f%%", bd$op_xgb_pct[late][1], bd$op_xgb_pct[late][2]), "13 and 14 September")
  put("st_fast_late", sprintf("%.0f and %.0f%%", bd$fast_pct[late][1], bd$fast_pct[late][2]))
  dm <- read_csv(st_file("domain"), show_col_types = FALSE)
  for (i in seq_len(nrow(dm))) put(paste0("st_out_", dm$feature[i]), sprintf("%.0f%%", dm$pct_outside[i]))
  put("st_n_out_half", sum(dm$pct_outside >= 50), "raw values with half or more points outside the training range")
  put("st_med_yield", sprintf("%.0f bu/ac", dm$steckler_median[dm$feature == "yld_vol_dry"]))

  sp <- read_csv(st_file("predictions"), show_col_types = FALSE)
  sx0 <- floor(min(sp$x) / 10) * 10; sy0 <- floor(min(sp$y) / 10) * 10
  long <- bind_rows(lapply(c("rf", "xgb"), function(m) data.frame(
    xr = sp$x - sx0, yr = sp$y - sy0, model = lab_model[[m]],
    label = factor(sp[[paste0("pred_", m)]], classes))))
  long$model <- factor(long$model, lab_model[c("rf", "xgb")])
  long <- long[order(match(long$label, classes)), ]
  sext <- c(max(long$xr), max(long$yr))
  p_st <- ggplot(long, aes(xr, yr, colour = label, size = label)) + geom_point() +
    facet_wrap(~model, nrow = 1) + scale_bar(200, x = 20, y = -45, size = 3) + class_scale(0.5, 2.6) +
    coord_equal(xlim = c(0, sext[1]), ylim = c(-70, sext[2]), expand = FALSE, clip = "off") +
    theme_map(9) + theme(legend.position = "top")
  save_fig(p_st, "steckler", 6.5, 5.4)
}

write_numbers()
