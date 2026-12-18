# 01_import_clean.R - read each labelled GeoPackage (read-only), reproject to
# EPSG:32611, keep the measured columns and the label, and write clean copies.
#
# Output per survey (data/processed): <stem>_clean.gpkg and <stem>_clean.csv
# Output (outputs/metrics): <stem>_dropped_columns.csv, <stem_all>_import_summary.csv

source("R/00_config.R")
source("R/utils.R")

raw_files  <- list.files(paths$raw, full.names = TRUE)
md5_before <- tools::md5sum(raw_files)

summary_rows <- list()

for (key in names(surveys)) {
  s <- surveys[[key]]
  x <- st_read(file.path(paths$raw, s$file), layer = s$layer, quiet = TRUE)
  cat(sprintf("\n== %s | %s | %d points | source CRS EPSG:%s\n",
              stem(key), s$file, nrow(x), st_crs(x)$epsg))

  # --- checks on the raw layer ---
  stopifnot(all(st_geometry_type(x) == "POINT"), !any(st_is_empty(x)))
  raw_lab <- x[[label_col]]
  unknown <- setdiff(unique(raw_lab), names(label_map))
  if (anyNA(raw_lab) || length(unknown)) stop("Unmapped or missing labels: ", paste(unknown, collapse = ", "))
  missing <- setdiff(s$keep, names(x))
  if (length(missing)) stop("Columns not found: ", paste(missing, collapse = ", "))

  # --- reproject before any distance work ---
  src_epsg <- st_crs(x)$epsg
  x  <- st_transform(x, crs_utm)
  xy <- st_coordinates(x)
  att <- st_drop_geometry(x)

  # point_id = row order in the raw file = logging order (checked below)
  out <- data.frame(point_id = seq_len(nrow(x)), x = xy[, 1], y = xy[, 2])
  for (nm in names(s$keep)) out[[nm]] <- att[[s$keep[[nm]]]]
  if (!is.null(s$time)) {
    out$time <- as.POSIXct(att[[s$time$col]], format = s$time$format, tz = "America/Edmonton")
    stopifnot(!anyNA(out$time))
  }
  if ("survey_date" %in% names(out)) out$survey_date <- as.Date(out$survey_date)
  out$label          <- factor(unname(label_map[raw_lab]), levels = classes)
  out$label_original <- raw_lab

  check_no_pii(out)

  # --- record what was dropped and why ---
  used    <- c(s$keep, s$time$col, label_col)
  dropped <- setdiff(names(att), used)
  drops   <- data.frame(column = dropped,
                        reason = vapply(dropped, function(cl) drop_reason(cl, att[[cl]]), character(1)),
                        row.names = NULL)
  write_csv(drops, file.path(paths$metrics, paste0(stem(key), "_dropped_columns.csv")))
  cat("Kept:", paste(names(s$keep), collapse = ", "), "\n")
  cat("Dropped", nrow(drops), "columns:\n")
  for (r in unique(drops$reason)) {
    cat(sprintf("  %-38s %s\n", r, paste(drops$column[drops$reason == r], collapse = ", ")))
  }

  # --- sanity checks on the clean table ---
  steps <- step_dist(out$x, out$y)
  n_dup <- sum(duplicated(round(xy, 2)))
  na_counts <- colSums(is.na(out[, names(s$keep), drop = FALSE]))
  cat(sprintf("Row order: median step %.2f m, %.1f%% of steps jump > 25 m\n",
              median(steps, na.rm = TRUE), 100 * mean(steps > 25, na.rm = TRUE)))
  if (!is.null(s$time)) cat("Time non-decreasing in row order:", all(diff(out$time) >= 0), "\n")
  cat("Duplicate locations:", n_dup, "| NA values:",
      if (any(na_counts > 0)) paste(names(na_counts)[na_counts > 0], na_counts[na_counts > 0], sep = "=", collapse = ", ") else "none",
      "\n")
  cat("Label mapping (raw -> class):\n")
  print(table(raw = out$label_original, class = out$label))

  # --- write ---
  out_sf <- st_as_sf(out, coords = c("x", "y"), crs = crs_utm, remove = FALSE)
  st_write(out_sf, file.path(paths$processed, paste0(stem(key), "_clean.gpkg")),
           layer = stem(key), delete_dsn = TRUE, quiet = TRUE)
  write_csv(out, file.path(paths$processed, paste0(stem(key), "_clean.csv")))

  tab <- table(out$label)
  summary_rows[[key]] <- data.frame(
    survey = key, year = s$year, crs_source = src_epsg,
    n_points = nrow(out), n_kept_cols = length(s$keep), n_dropped_cols = nrow(drops),
    clean = tab[["clean"]], operational_error = tab[["operational_error"]],
    local_outlier = tab[["local_outlier"]],
    pct_error = round(100 * mean(out$label != "clean"), 1),
    median_step_m = round(median(steps, na.rm = TRUE), 2),
    duplicate_locations = n_dup
  )
}

# Raw data must be byte-identical after the run
md5_after <- tools::md5sum(raw_files)
stopifnot(identical(md5_before, md5_after))
write_csv(data.frame(file = basename(raw_files), md5 = unname(md5_after)),
          file.path(paths$processed, "raw_checksums.csv"))

summary_df <- bind_rows(summary_rows)
write_csv(summary_df, file.path(paths$metrics, paste0(stem_all, "_import_summary.csv")))

cat("\n== Import summary\n")
print(summary_df, row.names = FALSE)
cat("\nRaw files unchanged (md5 verified). Wrote", nrow(summary_df) * 2, "files to", paths$processed, "\n")
