# 10_apply_steckler.R - apply the Field 15-16 yield models to a field they never saw
# (Steckler, 2023 harvest). Steckler has no expert labels, so nothing here is a score: the
# outputs describe how much each model flags, where, how often the two agree, and how far the
# new field's values sit from the training data. Same import rules as 01 and the same feature
# functions as 02 (utils_features.R). The models are used as saved by 04 and 05 (trained on all
# Field 15-16 yield points); nothing is retrained.
#
# Output (outputs/metrics): steckler_yield_2023_predictions.csv, _summary.csv, _by_day.csv,
#                           _domain.csv, _dropped_columns.csv

source("R/00_config.R")
source("R/utils.R")
source("R/utils_features.R")
source("R/utils_train.R")    # prob_matrix(), argmax_class()
source("R/learners.R")

s   <- steckler
ys  <- surveys[[s$model]]
out_stem <- sprintf("steckler_%s_%d", s$model, s$year)
src <- file.path(paths$raw, s$file)
md5_before <- tools::md5sum(src)

# ---------------------------------------------------------------- import (rules as in 01)
t0 <- Sys.time()
x <- st_read(file.path("/vsizip", src, s$shp), quiet = TRUE)
stopifnot(all(st_geometry_type(x) == "POINT"), !any(st_is_empty(x)))
missing <- setdiff(ys$keep, names(x))
if (length(missing)) stop("Columns not found: ", paste(missing, collapse = ", "))
n_raw <- nrow(x)
keep_rows <- seq(1, n_raw, by = s$thin)              # row order = logging order
# Logged distance is per record (1/5 s here, 1 s in Field 15-16): sum it over each block of
# 5 records so it covers the same one second as in training
dist_1s <- as.numeric(rowsum(x[[ys$keep[["distance_ft"]]]], ceiling(seq_len(n_raw) / s$thin)))
x <- st_transform(x[keep_rows, ], crs_utm)
xy  <- st_coordinates(x)
att <- st_drop_geometry(x)

d <- data.frame(point_id = keep_rows, x = xy[, 1], y = xy[, 2])
for (nm in names(ys$keep)) d[[nm]] <- att[[ys$keep[[nm]]]]
d$survey_date <- as.Date(d$survey_date)
d$distance_ft <- dist_1s
check_no_pii(d)

dropped <- setdiff(names(att), ys$keep)
drops <- data.frame(column = dropped,
                    reason = vapply(dropped, function(cl) drop_reason(cl, att[[cl]]), character(1)),
                    row.names = NULL)
write_csv(drops, file.path(paths$metrics, paste0(out_stem, "_dropped_columns.csv")))
na_counts <- colSums(is.na(d[, ys$features_raw]))
cat(sprintf("== %s: %d raw rows, kept every %dth = %d points, %d columns dropped, NAs: %s\n",
            out_stem, n_raw, s$thin, nrow(d), nrow(drops),
            if (any(na_counts > 0)) paste(names(na_counts)[na_counts > 0], na_counts[na_counts > 0], sep = "=", collapse = ", ") else "none"))

# ---------------------------------------------------------------- features (as in 02)
pts <- st_as_sf(d, coords = c("x", "y"), crs = crs_utm, remove = FALSE)
raw <- d[, ys$features_raw, drop = FALSE]
raw[] <- lapply(raw, fill_na_track)
X <- cbind(raw, traj_features(d), nb_features(pts, d, ys$values, feat$nb_radii),
           roll_features(d, ys$values, feat$roll_k), global_features(d, ys$values),
           edge_features(pts))
bad <- names(X)[vapply(X, function(v) any(!is.finite(v)), logical(1))]
if (length(bad)) stop("Non-finite values in: ", paste(bad, collapse = ", "))
secs_features <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

# ---------------------------------------------------------------- predict
t1 <- Sys.time()
m_rf  <- readRDS(file.path(paths$models, sprintf("%s_rf.rds", stem(s$model))))
m_xgb <- readRDS(file.path(paths$models, sprintf("%s_xgb.rds", stem(s$model))))
stopifnot(setequal(m_rf$features, names(X)), setequal(m_xgb$features, names(X)))
p_rf  <- prob_matrix(rf$predict(m_rf$model, X[, m_rf$features], NULL))
booster <- xgb.load.raw(m_xgb$model)
p_xgb <- prob_matrix(predict(booster, dmat(X[, m_xgb$features])))
secs_predict <- as.numeric(difftime(Sys.time(), t1, units = "secs"))

pred <- data.frame(point_id = d$point_id, x = d$x, y = d$y, survey_date = d$survey_date,
                   yld_vol_dry = d$yld_vol_dry, speed_mph = d$speed_mph,
                   dist_edge_m = X$dist_edge_m, turning = X$turning,
                   pred_rf = argmax_class(p_rf), pred_xgb = argmax_class(p_xgb),
                   conf_rf = apply(p_rf, 1, max), conf_xgb = apply(p_xgb, 1, max),
                   setNames(as.data.frame(p_xgb), paste0("prob_xgb_", classes)))
write_csv(pred, file.path(paths$metrics, paste0(out_stem, "_predictions.csv")))

# ---------------------------------------------------------------- summary
train <- read_csv(file.path(paths$processed, paste0(stem(s$model), "_features.csv")), show_col_types = FALSE)
fast <- d$speed_mph > quantile(train$speed_mph, 0.99)   # faster than 99% of training points
hull <- st_concave_hull(st_union(pts), ratio = 0.3)
summ <- list(
  n_raw = n_raw, n_points = nrow(d), thin = s$thin,
  date_first = format(min(d$survey_date)), date_last = format(max(d$survey_date)),
  area_ha = round(as.numeric(st_area(hull)) / 1e4, 1),
  median_step_m = round(median(X$step_prev_m), 2),
  secs_features = round(secs_features), secs_predict = round(secs_predict, 1),
  agree_class_pct = round(100 * mean(pred$pred_rf == pred$pred_xgb), 1),
  agree_error_pct = round(100 * mean((pred$pred_rf != "clean") == (pred$pred_xgb != "clean")), 1)
)
for (m in c("rf", "xgb")) {
  pc <- pred[[paste0("pred_", m)]]; cf <- pred[[paste0("conf_", m)]]
  err <- pc != "clean"
  for (cl in classes) summ[[sprintf("pct_%s_%s", m, cl)]] <- round(100 * mean(pc == cl), 1)
  summ[[sprintf("pct_%s_error", m)]]        <- round(100 * mean(err), 1)
  summ[[sprintf("edge20_%s_error", m)]]     <- round(100 * mean(pred$dist_edge_m[err] <= 20), 1)
  summ[[sprintf("edge20_%s_clean", m)]]     <- round(100 * mean(pred$dist_edge_m[!err] <= 20), 1)
  summ[[sprintf("turn_%s_error", m)]]       <- round(100 * mean(pred$turning[err] == 1), 1)
  summ[[sprintf("turn_%s_clean", m)]]       <- round(100 * mean(pred$turning[!err] == 1), 1)
  summ[[sprintf("lowconf_%s", m)]]          <- round(100 * mean(cf < 0.6), 1)
  summ[[sprintf("opfast_%s", m)]]           <- round(100 * mean(pc[fast] == "operational_error"), 1)
  summ[[sprintf("opslow_%s", m)]]           <- round(100 * mean(pc[!fast] == "operational_error"), 1)
}
summ$fast_pct <- round(100 * mean(fast), 1)
summ$fast_mph <- round(quantile(train$speed_mph, 0.99), 1)
summ_df <- data.frame(key = names(summ), value = unlist(lapply(summ, as.character)), row.names = NULL)
write_csv(summ_df, file.path(paths$metrics, paste0(out_stem, "_summary.csv")))

# Flags and driving by harvest day
by_day <- pred |> mutate(fast = fast) |> group_by(survey_date) |>
  summarise(n = n(), op_rf_pct = round(100 * mean(pred_rf == "operational_error"), 1),
            op_xgb_pct = round(100 * mean(pred_xgb == "operational_error"), 1),
            fast_pct = round(100 * mean(fast), 1), median_speed_mph = median(speed_mph),
            median_yield = median(yld_vol_dry), .groups = "drop")
write_csv(by_day, file.path(paths$metrics, paste0(out_stem, "_by_day.csv")))
cat("\nBy harvest day:\n"); print(as.data.frame(by_day), row.names = FALSE)

# How far Steckler sits from the training data: share of points outside the Field 15-16
# 1st to 99th percentile range, for every raw sensor value the models use
dom <- bind_rows(lapply(ys$features_raw, function(v) {
  q <- quantile(train[[v]], c(0.01, 0.99))
  data.frame(feature = v, train_median = median(train[[v]]), steckler_median = median(X[[v]]),
             train_q01 = q[[1]], train_q99 = q[[2]],
             pct_outside = round(100 * mean(X[[v]] < q[[1]] | X[[v]] > q[[2]]), 1))
}))
write_csv(dom, file.path(paths$metrics, paste0(out_stem, "_domain.csv")))

stopifnot(identical(md5_before, tools::md5sum(src)))
cat("\nSummary:\n"); print(summ_df, row.names = FALSE)
cat("\nOutside the Field 15-16 1st-99th percentile range:\n"); print(dom, row.names = FALSE)
cat("\nRaw file unchanged (md5 verified).\n")
