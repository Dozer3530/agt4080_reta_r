# utils.R - small helpers shared by the stage scripts.

# Why a raw column is not kept. Leakage = computed from the labels or by an earlier
# filtering run, so using it would hand the model the answer.
drop_reason <- function(col, values) {
  leakage <- c("Error.Type", "filtering_category", "error_flag", "error_reason",
               "user_classification", "external_annotation", "Score", "Score.V2",
               "consensus_score", "geostat_score", "is_turn", "is_short",
               "is_maneuver", "transect_id", "time_diff")
  derived <- c("dist_m", "bearing_deg", "speed_mps")
  coords  <- c("Latitude", "Longitude", "Long", "lat", "lon")
  if (col %in% leakage || grepl("^outlier_score_", col)) return("leakage (label or filter output)")
  if (col %in% derived) return("derived (recomputed in metres)")
  if (col %in% coords)  return("coordinates (geometry used instead)")
  if (length(unique(values)) == 1) return("constant")
  if (is.character(values)) return("text")
  "not used (redundant copy or ID)"
}

# Stop if any column name looks like it could hold operator or machine identity
check_no_pii <- function(df) {
  hits <- grep(pii_pattern, names(df), ignore.case = TRUE, value = TRUE)
  if (length(hits)) stop("Possible operator/serial columns: ", paste(hits, collapse = ", "))
  txt <- setdiff(names(df)[vapply(df, is.character, logical(1))], "label_original")
  if (length(txt)) stop("Unexpected text columns: ", paste(txt, collapse = ", "))
  invisible(TRUE)
}

# Distance (m) between consecutive points in logging order
step_dist <- function(x, y) c(NA, sqrt(diff(x)^2 + diff(y)^2))

# --- geometry along the track (bearings in degrees clockwise from north) ---
bearing   <- function(x0, y0, x1, y1) (atan2(x1 - x0, y1 - y0) * 180 / pi) %% 360
angdiff   <- function(a, b) { d <- abs(a - b) %% 360; pmin(d, 360 - d) }   # 0-180
angdiff180 <- function(a, b) { d <- abs(a - b) %% 180; pmin(d, 180 - d) } # 0-90, ignores direction
lag_n  <- function(v, k = 1) c(rep(NA, k), head(v, -k))
lead_n <- function(v, k = 1) c(tail(v, -k), rep(NA, k))

# Smallest scale used in robust z-scores, so flat areas (MAD = 0) don't divide by zero
scale_floor <- function(v) {
  m <- mad(v, na.rm = TRUE)
  if (!is.finite(m) || m == 0) m <- sd(v, na.rm = TRUE)
  0.1 * m
}

# Distance from each position to the nearest target position (both along-track, m)
dist_to_nearest <- function(pos, targets) {
  if (!length(targets)) return(rep(NA_real_, length(pos)))
  targets <- sort(targets)
  i  <- findInterval(pos, targets)
  lo <- ifelse(i >= 1, pos - targets[pmax(i, 1)], Inf)
  hi <- ifelse(i < length(targets), targets[pmin(i + 1, length(targets))] - pos, Inf)
  pmin(lo, hi)
}

# Fill NAs with the median of the non-missing values within +/- k rows
fill_na_track <- function(v, k = 5) {
  for (i in which(is.na(v))) {
    w <- v[max(1, i - k):min(length(v), i + k)]
    v[i] <- median(w, na.rm = TRUE)
  }
  v
}
