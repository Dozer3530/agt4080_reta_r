# utils_figures.R - chart style, helpers, shared charts and shared numbers for the class
# presentation (08_presentation_figures.R) and the technical report (09_report_figures.R).
#
# Colours are colour-blind safe: Okabe-Ito for categories (model, class, split role) and
# viridis / cividis for continuous values. Each variable keeps the same colours in every chart.
# Text is set in Carlito, which has the same letter widths as Calibri.
#
# The calling script sets out_dir (where figures and numbers.csv go) and may change bg
# (background colour) and fig_dpi before saving. Chart functions take text and mark sizes as
# arguments; the defaults are the slide sizes. Maps use metres from the field's south-west
# corner, so no real coordinates are shown.
#
# Needs R/00_config.R and R/utils.R sourced first.

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
  library(tidyr)
})

# ---------------------------------------------------------------- style
fam <- if ("Carlito" %in% systemfonts::system_fonts()$family) "Carlito" else {
  message("Carlito not installed (sudo apt install fonts-crosextra-carlito): using Liberation Sans")
  "Liberation Sans"
}
bg   <- "#FAF8F3"     # slide background (the report sets white)
ink  <- "#2B2B2B"     # text
ink2 <- "#8A8580"     # secondary text and outlines
fig_dpi   <- 220
grid_col  <- scales::alpha("#8A8580", 0.35)
col_model <- c(rf = "#0072B2", xgb = "#E69F00")                   # Okabe-Ito blue, orange
lab_model <- c(rf = "Random Forest", xgb = "XGBoost")
col_class <- c(clean = "#C2BCB3", operational_error = "#D55E00", local_outlier = "#CC79A7")
lab_class <- c(clean = "Clean", operational_error = "Operational error", local_outlier = "Local outlier")
col_role  <- c(train = "#56B4E9", buffer = "#C2BCB3", test = "#009E73")
lab_task  <- c(em38 = "EM38", veris = "Veris", yield = "Yield", loso = "Leave one\nsensor out")
off_model <- c(rf = 0.14, xgb = -0.14)   # vertical offset of each model's row in dot charts

yield_scale <- function(aes = "colour", ...) {
  f <- if (aes == "colour") scale_colour_viridis_c else scale_fill_viridis_c
  f(option = "D", end = 0.95, name = "Dry yield (bu/ac)", oob = scales::squish, ...)
}
share_scale <- function(limits) scale_fill_viridis_c(option = "E", limits = limits,
                                                     oob = scales::squish, na.value = "#ECE8E1", guide = "none")

theme_chart <- function(base = 14) {
  theme_minimal(base_size = base, base_family = fam) +
    theme(plot.background = element_rect(fill = bg, colour = NA),
          panel.grid.major = element_line(colour = grid_col, linewidth = 0.3),
          panel.grid.minor = element_blank(),
          text = element_text(colour = ink),
          axis.text = element_text(colour = ink, size = base - 1), axis.title = element_text(colour = ink, size = base),
          strip.text = element_text(colour = ink, hjust = 0, size = base),
          legend.position = "top", legend.justification = "left",
          legend.text = element_text(colour = ink, size = base - 1),
          plot.title.position = "plot", plot.margin = margin(4, 8, 4, 4))
}
theme_map <- function(base = 14) {
  theme_void(base_size = base, base_family = fam) +
    theme(plot.background = element_rect(fill = bg, colour = NA),
          text = element_text(colour = ink),
          plot.title = element_text(size = base, hjust = 0, margin = margin(0, 0, 4, 0)),
          strip.text = element_text(colour = ink, hjust = 0, size = base, margin = margin(0, 0, 4, 0)),
          legend.text = element_text(size = base - 1), legend.title = element_text(size = base - 1),
          plot.margin = margin(4, 4, 4, 4))
}
save_fig <- function(p, name, w, h) {
  f <- file.path(out_dir, paste0("fig_", name, ".png"))
  ggsave(f, p, width = w, height = h, dpi = fig_dpi, device = ragg::agg_png, bg = bg)
  cat(sprintf("  fig_%s.png  %.2f x %.2f in\n", name, w, h))
}

# ---------------------------------------------------------------- numbers
# Every number quoted in the slides or the report: key, value as shown, and where it comes from.
nums <- list()
put <- function(key, value, note = "") nums[[key]] <<- data.frame(key = key, value = as.character(value), note = note)
write_numbers <- function() {
  numbers <- bind_rows(nums)
  write_csv(numbers, file.path(out_dir, "numbers.csv"))
  cat(sprintf("Wrote %d numbers to %s/numbers.csv\n", nrow(numbers), out_dir))
}
comma <- function(x) formatC(round(x), big.mark = ",", format = "d")
d2 <- function(x) sprintf("%.2f", x)
d3 <- function(x) sprintf("%.3f", x)
pct1 <- function(x) sprintf("%.1f%%", x)
pval <- function(p) if (p < 0.001) "< 0.001" else if (p < 0.01) sprintf("%.3f", p) else sprintf("%.2f", p)
pct_range <- function(lo, hi) {   # "21 to 34%", or "3%" when both ends round the same
  a <- sprintf("%.0f", lo); b <- sprintf("%.0f", hi)
  if (a == b) paste0(a, "%") else sprintf("%s to %s%%", a, b)
}

# ---------------------------------------------------------------- inputs
keys  <- names(surveys)
tasks <- c(keys, "loso")
task_stem     <- function(t) if (t == "loso") paste0(stem_all, "_loso") else stem(t)
metric_csv    <- function(name) read_csv(file.path(paths$metrics, paste0(stem_all, "_", name, ".csv")),
                                         show_col_types = FALSE)
processed_csv <- function(k, what) read_csv(file.path(paths$processed, paste0(stem(k), "_", what, ".csv")),
                                            show_col_types = FALSE)
model_csv     <- function(t, m, what) read_csv(file.path(paths$metrics, sprintf("%s_%s_%s.csv", task_stem(t), m, what)),
                                               show_col_types = FALSE)

# Every point of every survey with its expert label, in metres from the field's SW corner
pts <- bind_rows(lapply(keys, function(k) {
  processed_csv(k, "clean") |>
    transmute(survey = k, point_id, x, y, label, value = .data[[surveys[[k]]$values[1]]])
}))
x0 <- floor(min(pts$x) / 10) * 10; y0 <- floor(min(pts$y) / 10) * 10
pts <- pts |> mutate(xr = x - x0, yr = y - y0, label = factor(label, classes))
ext <- c(xmax = max(pts$xr), ymax = max(pts$yr))

# Errors drawn on top of clean points, local outliers last (fewest)
ordered <- function(d) d[order(match(d$label, classes)), ]
ty <- ordered(filter(pts, survey == "yield"))

# ---------------------------------------------------------------- map helpers
scale_bar <- function(len = 100, x = 15, y = -28, size = 4, lw = 1) list(
  annotate("segment", x = x, xend = x + len, y = y, yend = y, linewidth = lw, colour = ink),
  annotate("text", x = x + len + 10, y = y, label = paste(len, "m"), hjust = 0, size = size,
           family = fam, colour = ink2))
map_coord <- coord_equal(xlim = c(0, ext[["xmax"]]), ylim = c(-40, ext[["ymax"]]), expand = FALSE, clip = "off")
class_scale <- function(pt = 1, key_size = 3.2) list(
  scale_colour_manual(values = col_class, labels = lab_class, name = NULL, drop = FALSE),
  scale_size_manual(values = pt * c(clean = 0.25, operational_error = 0.7, local_outlier = 0.9), guide = "none"),
  guides(colour = guide_legend(override.aes = list(size = key_size))))

# The 100 m blocks of one survey and the outer fold each block tests in
fold_blocks <- function(k) {
  processed_csv(k, "folds") |> distinct(block_id, outer_fold) |>
    separate(block_id, c("bx", "by"), sep = "_", convert = TRUE, remove = FALSE) |>
    mutate(xmin = bx * split$block_m - x0, ymin = by * split$block_m - y0,
           xmax = xmin + split$block_m, ymax = ymin + split$block_m)
}

# ---------------------------------------------------------------- results shared by charts and numbers
# Leave one sensor out, per test sensor. Same test points both ways: the pooled within-survey score
# (spatial folds) against the score when that survey's sensor was left out of training.
loso_vs_within <- function() {
  ms <- metric_csv("metrics_summary")
  metric_csv("fold_scores") |> filter(task == "loso") |> transmute(sensor = outer_fold, model, heldout = macro_f1) |>
    inner_join(ms |> filter(task %in% keys) |> transmute(sensor = task, model, within = macro_f1),
               by = c("sensor", "model")) |>
    mutate(drop = within - heldout, sk = factor(lab_task[sensor], rev(lab_task[keys])),
           yy = as.numeric(sk) + off_model[model])
}

# Feature groups, used to sum importance shares
group_of <- function(f) {
  case_when(
    f %in% c("altitude", "elevation_ft") ~ "Elevation",
    f == "dist_edge_m" ~ "Distance to field edge",
    grepl("^(step|turn|heading|dist_seg|seg_len|dist_to_turn|speed|dt_prev|turning)", f) ~ "Track geometry and speed",
    grepl("_nb(10|25)_|^n_nb|^density", f) ~ "Neighbours (10 / 25 m)",
    grepl("_roll_|_d_prev|_d_next", f) ~ "Along-track window",
    grepl("_global_z$|_pct_rank$", f) ~ "Whole-survey rank",
    TRUE ~ "Raw sensor values")
}
groups <- c("Neighbours (10 / 25 m)", "Along-track window", "Whole-survey rank", "Track geometry and speed",
            "Distance to field edge", "Raw sensor values", "Elevation")
short_task <- c(em38 = "EM38", veris = "Veris", yield = "Yield", loso = "LOSO")

# Share of each model's importance (%) that falls in each feature group, per task and model.
# RF: permutation importance; XGBoost: gain. Negative permutation values count as zero.
importance_shares <- function() {
  bind_rows(lapply(tasks, function(t) bind_rows(lapply(names(col_model), function(m)
    model_csv(t, m, "importance") |> mutate(task = t, model = m))))) |>
    mutate(group = group_of(feature)) |>
    group_by(task, model) |> mutate(share = 100 * pmax(importance, 0) / sum(pmax(importance, 0))) |>
    group_by(task, model, group) |> summarise(share = sum(share), .groups = "drop") |>
    complete(task, model, group = groups, fill = list(share = NA)) |>
    mutate(col = factor(sprintf("%s\n%s", short_task[task], c(rf = "RF", xgb = "XGB")[model]),
                        as.vector(outer(c("RF", "XGB"), short_task[tasks], function(m, t) sprintf("%s\n%s", t, m)))),
           group = factor(group, rev(groups)))
}

# How often tuning chose the edge of its grid (largest RF min.node.size, deepest XGBoost trees),
# over the 15 spatial outer folds: a hint that a wider grid might do better.
edge_count <- function(m, col) {
  sum(sapply(keys, function(k) {
    tu <- model_csv(k, m, "tuning")
    ch <- tu[tu$chosen, ]
    sum(ch[[col]] == max(tu[[col]]))
  }))
}

# ---------------------------------------------------------------- charts used in both the slides and the report
# The three surveys, coloured by expert label
plot_surveys <- function(base = 14, legend = "right", pt = 1, key_size = 3.2, bar_size = 4) {
  sv <- ordered(pts) |> mutate(panel = factor(lab_task[survey], lab_task[keys]))
  ggplot(sv, aes(xr, yr, colour = label, size = label)) +
    geom_point() + facet_wrap(~panel, nrow = 1) + scale_bar(size = bar_size) + class_scale(pt, key_size) +
    map_coord + theme_map(base) + theme(legend.position = legend)
}

# Spatial folds of the yield survey: blocks by fold, and fold 1's test blocks with the buffer
plot_folds <- function(base = 14, pt = 1, label_size = 4.4, key_size = 3.2, bar_size = 4) {
  blocks <- fold_blocks("yield")
  sp <- processed_csv("yield", "splits") |> filter(outer_fold == 1, inner_fold == 0)
  yf <- ty |> left_join(sp |> select(point_id, role), by = "point_id") |>
    mutate(role = factor(coalesce(role, "train"), c("train", "buffer", "test")))
  blk_coord <- coord_equal(xlim = c(min(blocks$xmin), max(blocks$xmax)), ylim = c(min(blocks$ymin) - 45, max(blocks$ymax)),
                           expand = FALSE, clip = "off")
  bar_blk <- scale_bar(100, x = min(blocks$xmin) + 10, y = min(blocks$ymin) - 28, size = bar_size)
  pa <- ggplot() +
    geom_point(data = ty, aes(xr, yr), colour = col_class[["clean"]], size = 0.12 * pt) +
    geom_rect(data = blocks, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = NA, colour = ink2, linewidth = 0.35) +
    geom_label(data = blocks, aes((xmin + xmax) / 2, (ymin + ymax) / 2, label = outer_fold),
               family = fam, size = label_size, linewidth = 0, fill = bg,
               label.padding = unit(0.1, "lines"), colour = ink) +
    bar_blk + labs(title = "100 m blocks, numbered by fold") + blk_coord + theme_map(base)
  tb <- filter(blocks, outer_fold == 1)
  pb <- ggplot() +
    geom_point(data = yf[order(yf$role), ], aes(xr, yr, colour = role), size = 0.2 * pt) +
    geom_rect(data = tb, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
              fill = NA, colour = ink, linewidth = 0.35) +
    scale_colour_manual(values = col_role, name = NULL,
                        labels = c(train = "Train", buffer = "Buffer (dropped)", test = "Test")) +
    guides(colour = guide_legend(override.aes = list(size = key_size))) +
    bar_blk + labs(title = "Fold 1 test blocks and buffer") + blk_coord + theme_map(base) +
    theme(legend.position = "bottom", legend.margin = margin(0, 0, 0, 0))
  (pa + pb) & theme(plot.background = element_rect(fill = bg, colour = NA))
}

# Macro F1 per task and model: pooled score (filled dot, printed) and each outer fold (rings)
plot_macro_f1 <- function(base = 15, pt_fold = 2.6, stroke_fold = 0.8, pt_mean = 6, lab_size = 5, key_size = 5) {
  tl <- function(t) factor(lab_task[t], rev(lab_task[tasks]))
  ms2 <- metric_csv("metrics_summary") |> mutate(tk = tl(task), yy = as.numeric(tk) + off_model[model])
  fs2 <- metric_csv("fold_scores") |> mutate(tk = tl(task), yy = as.numeric(tk) + off_model[model])
  ggplot() +
    geom_point(data = fs2, aes(macro_f1, yy, colour = model), shape = 1, size = pt_fold, stroke = stroke_fold) +
    geom_point(data = ms2, aes(macro_f1, yy, fill = model), shape = 21, colour = bg, size = pt_mean, stroke = 1) +
    geom_text(data = ms2, aes(0.965, yy, label = d3(macro_f1)), hjust = 1,
              family = fam, size = lab_size, colour = ink) +
    scale_colour_manual(values = col_model, guide = "none") +
    scale_fill_manual(values = col_model, labels = lab_model, name = NULL) +
    scale_y_continuous(breaks = seq_along(levels(ms2$tk)), labels = levels(ms2$tk), expand = expansion(add = 0.45)) +
    scale_x_continuous(limits = c(0.4, 0.97), breaks = seq(0.4, 0.9, 0.1), expand = expansion(mult = c(0, 0))) +
    guides(fill = guide_legend(override.aes = list(size = key_size))) +
    labs(x = "Macro F1 on held-out data (0 to 1)", y = NULL) +
    theme_chart(base) + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = ink, size = base))
}

# Leave one sensor out: within-survey score against the score with that sensor left out of training
plot_loso <- function(base = 15, pt = 4.2, stroke = 1.2, lw = 0.8, lab_size = 4.4, key_size = 4) {
  lo <- loso_vs_within()
  lo_long <- lo |> pivot_longer(c(within, heldout), names_to = "setting", values_to = "f1")
  ggplot() +
    geom_segment(data = lo, aes(x = within, xend = heldout, y = yy, yend = yy, colour = model),
                 linewidth = lw, show.legend = FALSE) +
    geom_point(data = lo_long, aes(f1, yy, colour = model, shape = setting), fill = bg, size = pt, stroke = stroke) +
    geom_text(data = lo, aes(heldout - 0.012, yy, label = d2(heldout)), hjust = 1, family = fam,
              size = lab_size, colour = ink) +
    scale_colour_manual(values = col_model, labels = lab_model, name = NULL) +
    scale_shape_manual(values = c(within = 21, heldout = 16), breaks = c("within", "heldout"), name = NULL,
                       labels = c(within = "Trained on the same survey", heldout = "Sensor left out of training")) +
    guides(colour = guide_legend(order = 1, override.aes = list(shape = 16, size = key_size)),
           shape = guide_legend(order = 2, override.aes = list(colour = ink2, size = key_size))) +
    scale_y_continuous(breaks = seq_along(levels(lo$sk)), labels = levels(lo$sk), expand = expansion(add = 0.45)) +
    scale_x_continuous(limits = c(0.4, 0.85), breaks = seq(0.4, 0.8, 0.1), expand = expansion(mult = c(0, 0))) +
    labs(x = "Macro F1 on the test sensor (0 to 1)", y = NULL) +
    theme_chart(base) + theme(panel.grid.major.y = element_blank(), legend.box = "vertical",
                              legend.box.just = "left", legend.spacing.y = unit(0.02, "in"),
                              axis.text.y = element_text(colour = ink, size = base))
}

# F1 per class, task and model
plot_per_class <- function(base = 14, lab_size = 4.1) {
  pch <- metric_csv("metrics_per_class") |>
    mutate(tk = factor(lab_task[task], rev(lab_task[tasks])), cl = factor(lab_class[class], lab_class),
           model = factor(model, c("xgb", "rf")))
  dodge <- position_dodge(width = 0.8)
  ggplot(pch, aes(f1, tk, fill = model)) +
    geom_col(position = dodge, width = 0.76, colour = bg, linewidth = 0.4) +
    geom_text(aes(label = d2(f1), x = f1 + 0.03), position = dodge, hjust = 0, family = fam,
              size = lab_size, colour = ink) +
    facet_wrap(~cl, nrow = 1) +
    scale_fill_manual(values = col_model, labels = lab_model, name = NULL, breaks = c("rf", "xgb")) +
    scale_x_continuous(limits = c(0, 1.25), breaks = c(0, 0.5, 1), expand = expansion(mult = c(0, 0))) +
    labs(x = "F1 score on held-out data (0 to 1)", y = NULL) +
    theme_chart(base) + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = ink, size = base),
                              panel.spacing.x = unit(1.2, "lines"))
}

# Confusion matrices for the yield survey (largest), row % = recall per expert label
plot_confusion <- function(base = 12, lab_size = 4.3, ncol = 1) {
  cf <- metric_csv("confusion") |> filter(task == "yield") |>
    mutate(model = factor(lab_model[model], lab_model),
           truth = factor(sub(" ", "\n", lab_class[truth]), rev(sub(" ", "\n", lab_class))),
           pred = factor(sub(" ", "\n", lab_class[pred]), sub(" ", "\n", lab_class)),
           lab = sprintf("%.0f%%", row_pct))
  ggplot(cf, aes(pred, truth, fill = row_pct)) +
    geom_tile(colour = bg, linewidth = 1) +
    geom_text(aes(label = lab, colour = row_pct < 55), family = fam, size = lab_size) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = ink), guide = "none") +
    share_scale(c(0, 100)) +
    facet_wrap(~model, ncol = ncol) +
    labs(x = "Model prediction", y = "Expert label") +
    theme_chart(base) + theme(panel.grid.major = element_blank(), axis.text = element_text(size = base - 1, colour = ink),
                              axis.title = element_text(size = base), strip.text = element_text(size = base + 1))
}

# Share of importance (%) per feature group, task and model
plot_importance <- function(base = 14, lab_size = 4.4) {
  ggplot(importance_shares(), aes(col, group, fill = share)) +
    geom_tile(colour = bg, linewidth = 1.2) +
    geom_text(aes(label = ifelse(is.na(share), "", sprintf("%.0f", share)), colour = !is.na(share) & share < 33),
              family = fam, size = lab_size) +
    share_scale(c(0, 60)) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = ink), guide = "none") +
    scale_x_discrete(position = "top") +
    labs(x = NULL, y = NULL) +
    theme_chart(base) + theme(panel.grid.major = element_blank(), axis.text.y = element_text(colour = ink, size = base),
                              axis.text.x = element_text(colour = ink, size = base - 1), axis.ticks = element_blank())
}

# ---------------------------------------------------------------- numbers used in both the slides and the report
put_shared_numbers <- function() {
  imp <- metric_csv("import_summary")
  for (k in keys) {
    r <- imp[imp$survey == k, ]
    put(paste0("n_", k), comma(r$n_points))
    put(paste0("pct_err_", k), pct1(r$pct_error))
    for (cl in classes) put(paste0("n_", cl, "_", k), comma(r[[cl]]))
    put(paste0("step_", k), sprintf("%.1f m", r$median_step_m), "median distance between logged points")
  }
  put("pct_err_lo", sprintf("%.0f", floor(min(imp$pct_error))), "lowest survey error share, rounded down")
  put("pct_err_hi", sprintf("%.0f", ceiling(max(imp$pct_error))), "highest survey error share, rounded up")
  put("n_total", comma(sum(imp$n_points)))
  put("n_errors_total", comma(sum(imp$operational_error + imp$local_outlier)))
  put("field_w", sprintf("%.0f m", diff(range(pts$x)))); put("field_h", sprintf("%.0f m", diff(range(pts$y))))
  yd <- processed_csv("yield", "clean")
  put("yield_dates", paste(format(range(as.Date(yd$survey_date)), "%d %b %Y"), collapse = " to "))

  # splits
  ssum <- metric_csv("split_summary")
  put("blocks_yield", nrow(fold_blocks("yield")))
  nblk <- sapply(keys, function(k) n_distinct(processed_csv(k, "folds")$block_id))
  put("blocks_range", paste(range(nblk), collapse = " to "))
  put("buffer_pct_mean", sprintf("%.0f%%", mean(ssum$pct_dropped_by_buffer)))
  put("buffer_pct_range", pct_range(min(ssum$pct_dropped_by_buffer), max(ssum$pct_dropped_by_buffer)))
  lso <- metric_csv("loso_summary")
  for (i in seq_len(nrow(lso))) put(paste0("loso_ntrain_", lso$outer_fold[i]), comma(lso$n_train[i]))
  dict <- metric_csv("feature_dictionary")
  for (k in keys) put(paste0("n_feat_", k), sum(dict$survey == k))
  put("n_feat_shared", sum(dict$group == "shared"))

  # headline scores and the RF / XGBoost comparison
  ms <- metric_csv("metrics_summary")
  for (i in seq_len(nrow(ms))) {
    k <- paste(ms$task[i], ms$model[i], sep = "_")
    put(paste0("f1_", k), d3(ms$macro_f1[i]))
    put(paste0("f1sd_", k), d3(ms$fold_f1_sd[i]))
    put(paste0("errrec_", k), sprintf("%.0f%%", 100 * ms$error_recall[i]), "share of expert-labelled errors the model flags")
    put(paste0("errprec_", k), sprintf("%.0f%%", 100 * ms$error_precision[i]), "share of model flags that are expert errors")
    put(paste0("bacc_", k), d3(ms$balanced_accuracy[i]))
  }
  within <- ms |> filter(task != "loso")
  for (m in names(col_model)) {
    w <- within[within$model == m, ]
    put(paste0("f1_within_range_", m), paste(d2(min(w$macro_f1)), "to", d2(max(w$macro_f1))))
  }
  cmp <- metric_csv("rf_vs_xgb")
  for (i in seq_len(nrow(cmp))) {
    k <- c(EM38 = "em38", Veris = "veris", Yield = "yield", `Leave-one-sensor-out` = "loso",
           `All 15 spatial folds` = "all15")[[cmp$comparison[i]]]
    put(paste0("diff_", k), sprintf("%+.3f", cmp$diff_xgb_minus_rf[i]), "XGBoost minus RF macro F1")
    put(paste0("xgbbetter_", k), sprintf("%d of %d", cmp$folds_xgb_better[i], cmp$folds[i]))
    if (!is.na(cmp$mcnemar_p[i])) put(paste0("mcnemar_", k), pval(cmp$mcnemar_p[i]))
    if (!is.na(cmp$wilcoxon_p[i])) put(paste0("wilcoxon_", k), pval(cmp$wilcoxon_p[i]))
  }

  # leave one sensor out, per test sensor
  lo <- loso_vs_within()
  for (i in seq_len(nrow(lo))) {
    put(sprintf("loso_f1_%s_%s", lo$sensor[i], lo$model[i]), d3(lo$heldout[i]))
    put(sprintf("loso_drop_%s_%s", lo$sensor[i], lo$model[i]), d2(lo$drop[i]))
  }
  put("loso_drop_range", paste(d2(min(lo$drop)), "to", d2(max(lo$drop))),
      "fall in macro F1 from within-survey folds to the left-out sensor")
  md <- lo |> group_by(sensor) |> summarise(d = mean(drop), .groups = "drop")
  put("loso_least_drop", lab_task[[md$sensor[which.min(md$d)]]], "test sensor with the smallest mean fall")

  # per class
  pc <- metric_csv("metrics_per_class")
  for (i in seq_len(nrow(pc))) put(sprintf("cf1_%s_%s_%s", pc$task[i], pc$model[i], pc$class[i]), d2(pc$f1[i]))
  for (cl in unique(pc$class)) {
    w <- pc$f1[pc$class == cl & pc$task != "loso"]
    put(paste0("cf1_range_", cl), sprintf("%s to %s", d2(min(w)), d2(max(w))), "class F1, both models, three surveys")
  }
  cf <- metric_csv("confusion")
  for (m in names(col_model)) for (cl in classes) {
    r <- cf |> filter(task == "yield", model == m, truth == cl)
    put(sprintf("recall_yield_%s_%s", m, cl), sprintf("%.0f%%", r$row_pct[r$pred == cl]))
    put(sprintf("asclean_yield_%s_%s", m, cl), sprintf("%.0f%%", r$row_pct[r$pred == "clean"]))
  }

  # what the models look at
  ip <- importance_shares()
  top <- ip |> filter(!is.na(share)) |> group_by(task, model) |> slice_max(share, n = 1) |> ungroup()
  for (i in seq_len(nrow(top))) put(sprintf("topgroup_%s_%s", top$task[i], top$model[i]),
                                    sprintf("%s (%.0f%%)", top$group[i], top$share[i]))
  nbshare <- ip |> filter(group == "Neighbours (10 / 25 m)", task != "loso")
  put("nb_share_range", pct_range(min(nbshare$share, na.rm = TRUE), max(nbshare$share, na.rm = TRUE)))
  gkey <- c("Neighbours (10 / 25 m)" = "nb", "Along-track window" = "window", "Whole-survey rank" = "rank",
            "Track geometry and speed" = "track", "Distance to field edge" = "edge",
            "Raw sensor values" = "raw", "Elevation" = "elev")
  rng <- ip |> filter(task != "loso", !is.na(share)) |> group_by(group, model) |>
    summarise(lo = min(share), hi = max(share), .groups = "drop")
  for (i in seq_len(nrow(rng))) put(sprintf("share_%s_%s", gkey[[as.character(rng$group[i])]], rng$model[i]),
                                    pct_range(rng$lo[i], rng$hi[i]),
                                    "share of importance, range over the three surveys")
  put("edge_rf", sprintf("%d of 15", edge_count("rf", "min.node.size")), "outer folds at the largest min.node.size tried")
  put("edge_xgb", sprintf("%d of 15", edge_count("xgb", "max_depth")), "outer folds at the deepest max_depth tried")

  # elevation check (07)
  el_file <- file.path(paths$metrics, paste0(stem_all, "_elevation_check.csv"))
  if (file.exists(el_file)) {
    el <- read_csv(el_file, show_col_types = FALSE)
    for (i in seq_len(nrow(el))) {
      k <- paste(el$task[i], el$model[i], sep = "_")
      put(paste0("elev_with_", k), d3(el$macro_f1_with[i]))
      put(paste0("elev_without_", k), d3(el$macro_f1_without[i]))
      put(paste0("elev_change_", k), sprintf("%+.3f", el$change[i]))
    }
    put("elev_change_range", sprintf("%+.3f to %+.3f", min(el$change), max(el$change)))
    put("elev_change_max", sprintf("%.3f", max(abs(el$change))), "largest absolute change in macro F1")
    els <- ip |> filter(group == "Elevation")
    put("elev_share_range", pct_range(min(els$share, na.rm = TRUE), max(els$share, na.rm = TRUE)))
  } else message("No elevation check yet: run R/07_check_elevation.R")
}

# Context from earlier RETA work, read only if those files exist on this machine:
# the ICPA/ConBAP 2026 paper (Komarnisky & Karp, 2026) and, for the slides, RETA-Bench.
context_files <- c(
  icpa      = path.expand("~/GIT/RETA_ML/reports/paper/paper_recon.json"),
  retabench = path.expand("~/GIT/Tahmid Project/results/aggregate/summary.csv"))
put_context_numbers <- function(retabench = FALSE) {
  if (file.exists(context_files[["icpa"]])) {
    ic <- jsonlite::fromJSON(context_files[["icpa"]])
    put("icpa_n_test", comma(ic$n_test))
    put("icpa_rf_op_f1", d2(ic$random_forest$per_class$Operational$f1))
    put("icpa_rf_local_f1", d2(ic$random_forest$per_class$Local$f1))
    put("icpa_xgb_op_f1", d2(ic$xgboost$per_class$Operational$f1))
    put("icpa_xgb_local_f1", d2(ic$xgboost$per_class$Local$f1))
    put("icpa_rf_macro", d2(ic$random_forest$macro_f1_present))
    put("icpa_xgb_macro", d2(ic$xgboost$macro_f1_present))
  } else message("ICPA summary not found, skipped")
  if (retabench) {
    if (file.exists(context_files[["retabench"]])) {
      rb <- read_csv(context_files[["retabench"]], show_col_types = FALSE)
      for (m in c("reta", "rf", "xgb", "heterogat", "hybrid_rules_rf")) for (pr in c("loso", "within_field")) {
        v <- rb$headline_macro_f1_mean[rb$method == m & rb$protocol == pr]
        if (length(v) == 1) put(sprintf("rb_%s_%s", pr, m), d2(v))
      }
    } else message("RETA-Bench summary not found, skipped")
  }
}
