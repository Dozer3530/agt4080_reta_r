# 02_features.R - build model features for each survey from the clean data.
# All distances are in metres (EPSG:32611). Features use measured values and positions only,
# never labels, so they are computed once per survey before the train/test split.
# Raw x/y are NOT features (the model would learn locations, not error patterns).
#
# Output: data/processed/<stem>_features.csv  (point_id, x, y, label, features)
#         outputs/metrics/<stem_all>_feature_dictionary.csv

source("R/00_config.R")
source("R/utils.R")
source("R/utils_features.R")

# ---------------------------------------------------------------- run
dict <- list()
for (key in names(surveys)) {
  t0 <- Sys.time()
  s  <- surveys[[key]]
  pts <- st_read(file.path(paths$processed, paste0(stem(key), "_clean.gpkg")), quiet = TRUE)
  stopifnot(st_crs(pts)$epsg == crs_utm)
  pts <- pts[order(pts$point_id), ]
  d   <- st_drop_geometry(pts)

  raw <- d[, s$features_raw, drop = FALSE]
  raw[] <- lapply(raw, fill_na_track)                      # Veris curve: 6 NAs

  parts <- list(
    raw        = raw,
    trajectory = traj_features(d),
    neighbour  = nb_features(pts, d, s$values, feat$nb_radii),
    rolling    = roll_features(d, s$values, feat$roll_k),
    survey     = global_features(d, s$values),
    position   = edge_features(pts)
  )
  X <- do.call(cbind, unname(parts))
  bad <- names(X)[vapply(X, function(v) any(!is.finite(v)), logical(1))]
  if (length(bad)) stop("Non-finite values in: ", paste(bad, collapse = ", "))

  out <- cbind(d[, c("point_id", "x", "y")], label = d$label, X)
  write_csv(out, file.path(paths$processed, paste0(stem(key), "_features.csv")))

  S <- shared_features(X, s$values[1])
  write_csv(cbind(survey = key, point_id = d$point_id, label = d$label, S),
            file.path(paths$processed, paste0(stem(key), "_features_loso.csv")))
  if (key == names(surveys)[1]) {
    dict[["shared"]] <- data.frame(survey = "all (LOSO)", feature = names(S), group = "shared",
                                   description = vapply(names(S), describe, character(1)), row.names = NULL)
  }

  grp <- rep(names(parts), vapply(parts, ncol, integer(1)))
  dict[[key]] <- data.frame(survey = key, feature = names(X), group = grp,
                            description = vapply(names(X), describe, character(1)), row.names = NULL)

  cat(sprintf("\n== %s: %d points, %d features (%.0f s)\n", stem(key), nrow(out), ncol(X),
              as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  print(table(group = factor(grp, levels = names(parts))))
  cat("Trajectory:", attr(parts$trajectory, "info"), "\nEdge:", attr(parts$position, "info"), "\n")

  # Signal check: medians by class for a few features (labels used for reporting only)
  v1 <- s$values[1]
  chk <- c("step_rel", "speed_rel", "heading_dev", "dist_to_turn_m", "dist_seg_start_m",
           "dist_edge_m", "n_nb10", paste0(v1, "_nb10_z"), paste0(v1, "_roll_z"))
  med_by <- sapply(chk, function(cl) tapply(if (grepl("_z$", cl)) abs(X[[cl]]) else X[[cl]], d$label, median))
  cat("Median by class (|z| for z-scores):\n")
  print(round(t(med_by), 2))
}

dict_df <- bind_rows(dict)
write_csv(dict_df, file.path(paths$metrics, paste0(stem_all, "_feature_dictionary.csv")))
cat(sprintf("\nShared (LOSO) feature set: %d features, same columns for every survey.\n",
            sum(dict_df$survey == "all (LOSO)")))
cat("Wrote", length(surveys), "within-survey and", length(surveys),
    "shared feature tables, and the feature dictionary.\n")
