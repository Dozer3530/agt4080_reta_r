# 03_split.R - spatial block cross-validation folds, shared by RF and XGBoost.
#
# Points fall into 100 m grid blocks. Whole blocks go to 5 outer folds (test sets), so
# neighbouring points stay together. Training points within 25 m of the test blocks are
# dropped (buffer = largest neighbour radius), so no test point's neighbourhood is in the
# training set. Inside each outer training set, blocks are split again into 3 inner folds
# for tuning, with the same buffer.
#
# Second protocol, leave-one-sensor-out (LOSO): train on two surveys, test on the third
# (3 outer folds). Tuning inside it is also leave-one-sensor-out: train on one of the two
# training surveys, validate on the other. Different surveys, so no spatial buffer.
#
# Output: data/processed/<stem>_folds.csv    point_id, block_id, outer_fold
#         data/processed/<stem>_splits.csv   outer_fold, inner_fold (0 = outer level), point_id, role
#         data/processed/<stem_all>_loso_splits.csv  outer_fold, inner_fold ("none" = outer level),
#                                                    survey, point_id, role
#         outputs/metrics/<stem_all>_split_summary.csv, <stem_all>_loso_summary.csv
#         outputs/figures/<stem_all>_spatial_folds.png, ..._fold1_buffer.png

source("R/00_config.R")
source("R/utils.R")
suppressPackageStartupMessages(library(ggplot2))

# Try many random block -> fold assignments (equal blocks per fold) and keep the one whose
# class counts per fold are closest to an even split. Rare classes count as much as clean.
assign_blocks <- function(counts, k, n_tries, seed) {
  set.seed(seed)
  tgt <- matrix(pmax(colSums(counts) / k, 1), k, ncol(counts), byrow = TRUE)
  best <- NULL; best_score <- Inf
  for (t in seq_len(n_tries)) {
    f  <- sample(rep_len(seq_len(k), nrow(counts)))
    fc <- rowsum(counts, f, reorder = TRUE)
    score <- sum(((fc - tgt) / tgt)^2)
    if (score < best_score) { best <- f; best_score <- score }
  }
  setNames(best, rownames(counts))
}

block_counts <- function(block_id, label) unclass(table(block_id, factor(label, levels = classes)))

block_squares <- function(ids, size) {
  ij <- matrix(as.numeric(unlist(strsplit(ids, "_"))), ncol = 2, byrow = TRUE) * size
  st_sf(block_id = ids, geometry = st_sfc(lapply(seq_along(ids), function(r) {
    x0 <- ij[r, 1]; y0 <- ij[r, 2]
    st_polygon(list(rbind(c(x0, y0), c(x0 + size, y0), c(x0 + size, y0 + size),
                          c(x0, y0 + size), c(x0, y0))))
  }), crs = crs_utm))
}

# Role of each point when `held` blocks are held out: held / buffer / train
roles_for <- function(pts, block_id, held, blocks, held_name) {
  zone <- st_buffer(st_union(blocks[blocks$block_id %in% held, ]), split$buffer_m)
  near <- lengths(st_intersects(pts, zone)) > 0
  ifelse(block_id %in% held, held_name, ifelse(near, "buffer", "train"))
}

summary_rows <- list(); fold_maps <- list(); role_maps <- list()

for (key in names(surveys)) {
  d <- read_csv(file.path(paths$processed, paste0(stem(key), "_features.csv")),
                col_select = c(point_id, x, y, label), show_col_types = FALSE)
  pts <- st_as_sf(d, coords = c("x", "y"), crs = crs_utm, remove = FALSE)
  d$block_id <- paste(floor(d$x / split$block_m), floor(d$y / split$block_m), sep = "_")

  counts <- block_counts(d$block_id, d$label)
  blocks <- block_squares(rownames(counts), split$block_m)
  outer  <- assign_blocks(counts, split$k_outer, split$n_tries, seed)
  d$outer_fold <- unname(outer[d$block_id])

  rows <- list()
  for (k in seq_len(split$k_outer)) {
    role <- roles_for(pts, d$block_id, names(outer)[outer == k], blocks, "test")
    rows[[length(rows) + 1]] <- data.frame(outer_fold = k, inner_fold = 0L, point_id = d$point_id, role = role)

    tr <- role == "train"
    inner <- assign_blocks(block_counts(d$block_id[tr], d$label[tr]), split$k_inner,
                           split$n_tries, seed + k)
    inner_min <- c()
    for (j in seq_len(split$k_inner)) {
      r_in <- roles_for(pts[tr, ], d$block_id[tr], names(inner)[inner == j], blocks, "valid")
      rows[[length(rows) + 1]] <- data.frame(outer_fold = k, inner_fold = j,
                                             point_id = d$point_id[tr], role = r_in)
      inner_min <- c(inner_min, min(table(factor(d$label[tr][r_in == "valid"], levels = classes))))
    }

    tc <- table(factor(d$label[role == "test"], levels = classes))
    summary_rows[[length(summary_rows) + 1]] <- data.frame(
      survey = key, year = surveys[[key]]$year, outer_fold = k,
      test_blocks = sum(outer == k), n_test = sum(role == "test"),
      n_train = sum(tr), n_buffer = sum(role == "buffer"),
      pct_dropped_by_buffer = round(100 * sum(role == "buffer") / sum(role != "test"), 1),
      test_clean = tc[["clean"]], test_operational_error = tc[["operational_error"]],
      test_local_outlier = tc[["local_outlier"]],
      min_class_in_inner_valid = min(inner_min)
    )
    if (k == 1) role_maps[[key]] <- data.frame(survey = key, x = d$x, y = d$y, role = role)
  }
  splits <- bind_rows(rows)

  write_csv(d[, c("point_id", "block_id", "outer_fold")],
            file.path(paths$processed, paste0(stem(key), "_folds.csv")))
  write_csv(splits, file.path(paths$processed, paste0(stem(key), "_splits.csv")))

  cen <- st_coordinates(st_centroid(st_geometry(blocks)))
  fold_maps[[key]] <- data.frame(survey = key, block_id = blocks$block_id,
                                 x = cen[, 1], y = cen[, 2], fold = factor(outer[blocks$block_id]))
  cat(sprintf("== %s: %d blocks -> %d outer folds (%s blocks each); %d split rows\n",
              stem(key), nrow(counts), split$k_outer,
              paste(table(outer), collapse = "/"), nrow(splits)))
}

summary_df <- bind_rows(summary_rows)
write_csv(summary_df, file.path(paths$metrics, paste0(stem_all, "_split_summary.csv")))
cat("\n== Outer folds (test set per fold; buffer = training points dropped within",
    split$buffer_m, "m of the test blocks)\n")
print(as.data.frame(summary_df), row.names = FALSE)

# ---------------------------------------------------------------- leave-one-sensor-out
keys <- names(surveys)
lab <- bind_rows(lapply(keys, function(k)
  read_csv(file.path(paths$processed, paste0(stem(k), "_features_loso.csv")),
           col_select = c(survey, point_id, label), show_col_types = FALSE)))

loso_rows <- list(); loso_sum <- list()
for (test in keys) {
  loso_rows[[length(loso_rows) + 1]] <- data.frame(
    outer_fold = test, inner_fold = "none", survey = lab$survey, point_id = lab$point_id,
    role = ifelse(lab$survey == test, "test", "train"))
  for (val in setdiff(keys, test)) {
    tr <- lab$survey != test
    loso_rows[[length(loso_rows) + 1]] <- data.frame(
      outer_fold = test, inner_fold = val, survey = lab$survey[tr], point_id = lab$point_id[tr],
      role = ifelse(lab$survey[tr] == val, "valid", "train"))
  }
  tc <- table(factor(lab$label[lab$survey == test], levels = classes))
  loso_sum[[test]] <- data.frame(
    outer_fold = test, train_surveys = paste(setdiff(keys, test), collapse = " + "),
    n_train = sum(lab$survey != test), n_test = sum(lab$survey == test),
    test_clean = tc[["clean"]], test_operational_error = tc[["operational_error"]],
    test_local_outlier = tc[["local_outlier"]])
}
loso_splits <- bind_rows(loso_rows)
write_csv(loso_splits, file.path(paths$processed, paste0(stem_all, "_loso_splits.csv")))
loso_df <- bind_rows(loso_sum)
write_csv(loso_df, file.path(paths$metrics, paste0(stem_all, "_loso_summary.csv")))
cat("\n== Leave-one-sensor-out (", nrow(loso_splits), "split rows)\n")
print(loso_df, row.names = FALSE)

# ---------------------------------------------------------------- figures
# Coordinates shown as metres from the field's south-west grid corner (no raw UTM values).
ink <- "#0b0b0b"; ink2 <- "#52514e"; grid_col <- "#e1e0d9"; surface <- "#fcfcfb"
fold_cols <- c("1" = "#2a78d6", "2" = "#eb6834", "3" = "#1baf7a", "4" = "#eda100", "5" = "#e87ba4")
fm <- bind_rows(fold_maps); rm_ <- bind_rows(role_maps)
x0 <- min(fm$x) - split$block_m / 2; y0 <- min(fm$y) - split$block_m / 2
fm$survey <- factor(fm$survey, names(surveys), sapply(names(surveys), stem))
rm_$survey <- factor(rm_$survey, names(surveys), sapply(names(surveys), stem))

theme_map <- theme_minimal(base_size = 10) +
  theme(plot.background = element_rect(fill = surface, colour = NA),
        panel.grid = element_line(colour = grid_col, linewidth = 0.25),
        text = element_text(colour = ink), axis.text = element_text(colour = ink2),
        strip.text = element_text(face = "bold", colour = ink), legend.position = "top")

p1 <- ggplot(fm, aes(x - x0, y - y0)) +
  geom_tile(aes(fill = fold), width = split$block_m, height = split$block_m,
            colour = surface, linewidth = 0.8) +
  geom_point(data = rm_, aes(x - x0, y - y0), inherit.aes = FALSE,
             size = 0.05, stroke = 0, colour = ink, alpha = 0.35) +   # where the points are
  geom_label(aes(label = fold), colour = ink, fill = surface, size = 2.6,
             linewidth = 0, label.padding = unit(0.12, "lines")) +
  scale_fill_manual(values = fold_cols, name = "Outer fold") +
  facet_wrap(~survey) + coord_equal() +
  labs(x = "Easting from field corner (m)", y = "Northing from field corner (m)",
       title = "Spatial blocks (100 m) assigned to 5 outer folds") + theme_map
ggsave(file.path(paths$figures, paste0(stem_all, "_spatial_folds.png")), p1,
       width = 9, height = 4.6, dpi = 150)

role_cols <- c(train = "#2a78d6", test = "#eb6834", buffer = "#c3c2b7")
rm_$role <- factor(rm_$role, c("train", "test", "buffer"))
p2 <- ggplot(rm_, aes(x - x0, y - y0, colour = role)) +
  geom_point(size = 0.25, stroke = 0) +
  scale_colour_manual(values = role_cols, name = "Outer fold 1",
                      labels = c(train = "Train", test = "Test",
                                 buffer = sprintf("Buffer (dropped, within %g m)", split$buffer_m)),
                      guide = guide_legend(override.aes = list(size = 3))) +
  facet_wrap(~survey) + coord_equal() +
  labs(x = "Easting from field corner (m)", y = "Northing from field corner (m)",
       title = "Fold 1: test blocks, buffer and training points") + theme_map
ggsave(file.path(paths$figures, paste0(stem_all, "_fold1_buffer.png")), p2,
       width = 9, height = 4.6, dpi = 150)
cat("\nWrote split tables, summary and 2 figures.\n")
