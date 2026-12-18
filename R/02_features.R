# 02_features.R - build model features for each survey from the clean data.
# All distances are in metres (EPSG:32611). Features use measured values and positions only,
# never labels, so they are computed once per survey before the train/test split.
# Raw x/y are NOT features (the model would learn locations, not error patterns).
#
# Output: data/processed/<stem>_features.csv  (point_id, x, y, label, features)
#         outputs/metrics/<stem_all>_feature_dictionary.csv

source("R/00_config.R")
source("R/utils.R")

# ---------------------------------------------------------------- trajectory
traj_features <- function(d) {
  n <- nrow(d)
  step_prev <- step_dist(d$x, d$y)
  med_step  <- median(step_prev, na.rm = TRUE)

  # Segment breaks: long jumps, time gaps (EM38), pass or day changes (yield)
  brk <- !is.na(step_prev) & step_prev > feat$jump_m
  tsec <- if ("time" %in% names(d)) as.numeric(d$time) else NULL
  if (!is.null(tsec)) brk <- brk | c(FALSE, diff(tsec) > feat$gap_s)
  if ("pass_num" %in% names(d)) brk <- brk | c(FALSE, diff(d$pass_num) != 0)
  if ("survey_date" %in% names(d)) brk <- brk | c(FALSE, diff(as.numeric(d$survey_date)) != 0)
  brk[1] <- TRUE

  # Along-track distance (jumps not counted)
  step0 <- ifelse(is.na(step_prev) | brk, 0, step_prev)
  cd <- cumsum(step0)

  # Heading change over ~15 m either side marks turning (EM38 turns are wide)
  w <- max(2L, round(feat$turn_win_m / med_step))
  b_in  <- bearing(lag_n(d$x, w), lag_n(d$y, w), d$x, d$y)
  b_out <- bearing(d$x, d$y, lead_n(d$x, w), lead_n(d$y, w))
  turn_w <- angdiff(b_in, b_out); turn_w[is.na(turn_w)] <- 0
  turning <- turn_w > feat$turn_deg

  b1_in  <- bearing(lag_n(d$x), lag_n(d$y), d$x, d$y)
  b1_out <- bearing(d$x, d$y, lead_n(d$x), lead_n(d$y))
  turn_1 <- angdiff(b1_in, b1_out); turn_1[is.na(turn_1)] <- 0
  heading <- ifelse(is.na(b_out), b_in, b_out)

  # Deviation from the field's main pass direction (headlands run across it)
  h <- heading[!turning] %% 180
  tb <- table(cut(h, seq(0, 180, 5), include.lowest = TRUE))
  dom <- 2.5 + 5 * (which.max(tb) - 1)
  heading_dev <- angdiff180(heading, dom)

  # Segments alternate pass / turn; position within the current segment
  seg <- cumsum(brk | c(TRUE, diff(turning) != 0))
  seg_start <- ave(cd, seg, FUN = min)
  seg_end   <- ave(cd, seg, FUN = max)
  dist_turn <- dist_to_nearest(cd, cd[turning])
  dist_turn[is.na(dist_turn)] <- 500
  dist_turn <- pmin(dist_turn, 500)

  # Speed: EM38 from timestamps over +/- 5 points, others from the logged speed
  if (!is.null(tsec)) {
    i1 <- pmax(1, seq_len(n) - 5); i2 <- pmin(n, seq_len(n) + 5)
    dt <- tsec[i2] - tsec[i1]
    speed <- ifelse(dt > 0, (cd[i2] - cd[i1]) / dt, NA)
    speed[is.na(speed)] <- median(speed, na.rm = TRUE)
  } else {
    speed <- d$speed_mph * 0.44704
  }
  speed_ref <- runmed(speed, 21, endrule = "median")
  speed_rel <- ifelse(speed_ref > 0, speed / speed_ref, 1)
  speed_diff <- speed - lag_n(speed); speed_diff[is.na(speed_diff)] <- 0

  step_next <- lead_n(step_prev)
  step_prev[is.na(step_prev)] <- step_next[is.na(step_prev)]
  step_next[is.na(step_next)] <- step_prev[is.na(step_next)]

  out <- data.frame(
    step_prev_m = step_prev, step_next_m = step_next, step_rel = step_prev / med_step,
    turn_angle_1 = turn_1, turn_angle_w = turn_w, turning = as.integer(turning),
    heading_dev = heading_dev,
    dist_seg_start_m = cd - seg_start, dist_seg_end_m = seg_end - cd,
    seg_len_m = seg_end - seg_start, dist_to_turn_m = dist_turn,
    speed_rel = speed_rel, speed_diff = speed_diff
  )
  if (!is.null(tsec)) {   # EM38 has no logged speed: add computed speed and time gap
    out$speed_ms <- speed
    out$dt_prev_s <- c(0, diff(tsec))
  }
  attr(out, "info") <- sprintf("turn window +/-%d pts, main direction %.1f deg, %d segments, %.1f%% turning",
                               w, dom, max(seg), 100 * mean(turning))
  out
}

# ---------------------------------------------------------------- neighbours
# Neighbours within r metres (excluding the point itself). st_is_within_distance() gives the
# same pairs but took 260 s on the yield survey; a buffer polygon drawn just outside the circle
# + st_intersects() finds candidates in ~2 s, then an exact distance check trims them.
neighbours_within <- function(pts, r, q = 8) {
  xy   <- st_coordinates(pts)
  buf  <- st_buffer(st_geometry(pts), r / cos(pi / (4 * q)), nQuadSegs = q)
  cand <- st_intersects(buf, pts)
  lapply(seq_along(cand), function(i) {
    j <- cand[[i]]
    j[j != i & (xy[j, 1] - xy[i, 1])^2 + (xy[j, 2] - xy[i, 2])^2 <= r^2]
  })
}

nb_features <- function(pts, d, values, radii) {
  out <- list()
  for (r in radii) {
    nb <- neighbours_within(pts, r)
    out[[sprintf("n_nb%d", r)]] <- lengths(nb)
    for (v in values) {
      vals <- d[[v]]
      st <- vapply(nb, function(j) {
        if (!length(j)) return(c(NA_real_, NA_real_))
        m <- median(vals[j]); c(m, median(abs(vals[j] - m)))
      }, numeric(2))
      med <- st[1, ]; madv <- st[2, ]
      iso <- is.na(med)                                           # no neighbours in range
      med[iso] <- vals[iso]; madv[iso] <- 0
      p <- sprintf("%s_nb%d_", v, r)
      out[[paste0(p, "med")]]  <- med
      out[[paste0(p, "mad")]]  <- madv
      out[[paste0(p, "diff")]] <- vals - med
      out[[paste0(p, "z")]]    <- (vals - med) / pmax(1.4826 * madv, scale_floor(vals))
    }
  }
  as.data.frame(out)
}

# ---------------------------------------------------------------- rolling (along track)
roll_features <- function(d, values, k) {
  out <- list()
  for (v in values) {
    vals <- d[[v]]
    rmed <- runmed(vals, k, endrule = "median")
    rmad <- runmed(abs(vals - rmed), k, endrule = "median")
    d_prev <- vals - lag_n(vals); d_prev[is.na(d_prev)] <- 0
    d_next <- lead_n(vals) - vals; d_next[is.na(d_next)] <- 0
    out[[paste0(v, "_roll_med")]] <- rmed
    out[[paste0(v, "_roll_z")]]   <- (vals - rmed) / pmax(1.4826 * rmad, scale_floor(vals))
    out[[paste0(v, "_d_prev")]]   <- d_prev
    out[[paste0(v, "_d_next")]]   <- d_next
  }
  as.data.frame(out)
}

# ---------------------------------------------------------------- whole survey
global_features <- function(d, values) {
  out <- list()
  for (v in values) {
    vals <- d[[v]]
    out[[paste0(v, "_global_z")]] <- (vals - median(vals)) / max(mad(vals), scale_floor(vals))
    out[[paste0(v, "_pct_rank")]] <- rank(vals) / length(vals)
  }
  as.data.frame(out)
}

# ---------------------------------------------------------------- field edge
edge_features <- function(pts) {
  hull <- st_concave_hull(st_union(pts), ratio = 0.3)
  area_ratio <- as.numeric(st_area(hull) / st_area(st_convex_hull(st_union(pts))))
  out <- data.frame(dist_edge_m = as.numeric(st_distance(pts, st_boundary(hull))))
  attr(out, "info") <- sprintf("concave hull = %.0f%% of convex hull area", 100 * area_ratio)
  out
}

# ---------------------------------------------------------------- descriptions
describe <- function(f) {
  fixed <- c(
    step_prev_m = "Distance to previous point (m)", step_next_m = "Distance to next point (m)",
    step_rel = "Step distance / survey median step", turn_angle_1 = "Heading change at this point (deg)",
    turn_angle_w = sprintf("Heading change over ~%g m either side (deg)", feat$turn_win_m),
    turning = sprintf("1 if turning (turn_angle_w > %g deg)", feat$turn_deg),
    heading_dev = "Deviation from main pass direction (0-90 deg)",
    dist_seg_start_m = "Along-track distance since segment start (m)",
    dist_seg_end_m = "Along-track distance to segment end (m)", seg_len_m = "Segment length (m)",
    dist_to_turn_m = "Along-track distance to nearest turn (m, capped 500)",
    speed_rel = "Speed / rolling median speed (21 pts)", speed_diff = "Speed change from previous point (m/s)",
    speed_ms = "Speed from timestamps over +/-5 points (m/s)", dt_prev_s = "Time since previous point (s)",
    dist_edge_m = "Distance to field edge, concave hull (m)",
    step_next_rel = "Next step distance / survey median step",
    density10_rel = "Neighbours within 10 m / survey median count",
    density25_rel = "Neighbours within 25 m / survey median count"
  )
  if (f %in% names(fixed)) return(fixed[[f]])
  if (grepl("^n_nb", f)) return(sprintf("Neighbours within %s m", sub("n_nb", "", f)))
  pats <- c(
    "_nb(\\d+)_med$"  = "Median of neighbours within \\1 m",
    "_nb(\\d+)_mad$"  = "MAD of neighbours within \\1 m",
    "_nb(\\d+)_diff$" = "Value minus neighbour median (\\1 m)",
    "_nb(\\d+)_z$"    = "Robust z vs neighbours within \\1 m",
    "_roll_med$" = "Rolling median along track (11 pts)",
    "_roll_z$"   = "Robust z vs rolling window (11 pts)",
    "_d_prev$"   = "Change from previous point", "_d_next$" = "Change to next point",
    "_global_z$" = "Robust z vs whole survey", "_pct_rank$" = "Percentile rank in survey",
    "_nb(\\d+)_mad_rel$" = "Neighbour MAD within \\1 m / survey MAD",
    "_d_prev_rel$" = "Change from previous point / survey MAD",
    "_d_next_rel$" = "Change to next point / survey MAD"
  )
  for (p in names(pats)) if (grepl(p, f)) {
    return(sprintf("%s (%s)", sub(paste0(".*", p), pats[[p]], f), sub(p, "", f)))
  }
  "Measured value as logged"
}

# ---------------------------------------------------------------- shared set (LOSO)
# Leave-one-sensor-out trains on two surveys and tests on the third, so it needs features
# that mean the same thing for every sensor: unit-free versions computed on each survey's
# main value (EM38 ec_shallow, Veris ec_sh, yield yld_vol_dry), plus track and position.
shared_features <- function(X, v) {
  g_mad <- max(mad(X[[v]]), scale_floor(X[[v]]))
  data.frame(
    step_rel = X$step_rel,
    step_next_rel = X$step_next_m / median(X$step_prev_m),
    turn_angle_1 = X$turn_angle_1, turn_angle_w = X$turn_angle_w, turning = X$turning,
    heading_dev = X$heading_dev, dist_seg_start_m = X$dist_seg_start_m,
    dist_seg_end_m = X$dist_seg_end_m, seg_len_m = X$seg_len_m,
    dist_to_turn_m = X$dist_to_turn_m, speed_rel = X$speed_rel, dist_edge_m = X$dist_edge_m,
    density10_rel = X$n_nb10 / max(1, median(X$n_nb10)),
    density25_rel = X$n_nb25 / max(1, median(X$n_nb25)),
    value_nb10_z = X[[paste0(v, "_nb10_z")]], value_nb25_z = X[[paste0(v, "_nb25_z")]],
    value_roll_z = X[[paste0(v, "_roll_z")]], value_global_z = X[[paste0(v, "_global_z")]],
    value_pct_rank = X[[paste0(v, "_pct_rank")]],
    value_nb10_mad_rel = X[[paste0(v, "_nb10_mad")]] / g_mad,
    value_nb25_mad_rel = X[[paste0(v, "_nb25_mad")]] / g_mad,
    value_d_prev_rel = X[[paste0(v, "_d_prev")]] / g_mad,
    value_d_next_rel = X[[paste0(v, "_d_next")]] / g_mad
  )
}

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
