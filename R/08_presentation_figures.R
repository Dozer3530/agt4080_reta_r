# 08_presentation_figures.R - charts and numbers for the AGT 4080 class presentation.
#
# Every chart and every number on the slides is made here, from this project's own
# outputs (stages 01-07). Style, the charts the slides share with the report, and the
# shared numbers are in R/utils_figures.R. Context numbers from earlier RETA work (the
# ICPA/ConBAP 2026 paper summary and RETA-Bench) are read if those files exist on this
# machine, and skipped with a message if not.
#
# Maps use metres from the field's south-west corner: no real coordinates are shown.
#
# Run after 06_evaluate_compare.R and 07_check_elevation.R.
# Output (outputs/presentation): fig_*.png, each sized for its place on a 13.33 x 7.5 in
#   slide (so 1 pt of text in the figure is 1 pt on the slide; see build_deck.py), and numbers.csv.

source("R/00_config.R")
source("R/utils.R")
source("R/utils_figures.R")

out_dir <- "outputs/presentation"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

put_shared_numbers()
put_context_numbers(retabench = TRUE)

cat("Figures:\n")
qv <- quantile(ty$value, c(0.01, 0.99))   # yield colour limits, shared by every yield map

# ---------------------------------------------------------------- slide 2: values vs labels (yield)
pa <- ggplot(ty[order(abs(ty$value - median(ty$value))), ], aes(xr, yr, colour = value)) +
  geom_point(size = 0.3) + scale_bar() +
  yield_scale("colour", limits = qv, breaks = c(30, 60, 90, 120)) +
  guides(colour = guide_colourbar(barwidth = unit(4.2, "cm"), barheight = unit(0.35, "cm"),
                                  title.position = "top")) +
  labs(title = "Logged dry yield") + map_coord + theme_map(14) +
  theme(legend.position = "top", legend.justification = "left")
pb <- ggplot(ty, aes(xr, yr, colour = label, size = label)) +
  geom_point() + scale_bar() + class_scale() +
  guides(colour = guide_legend(ncol = 1, override.aes = list(size = 3.2))) +
  labs(title = "Expert labels") + map_coord + theme_map(14) +
  theme(legend.position = "top", legend.justification = "left")
save_fig((pa + pb) & theme(plot.background = element_rect(fill = bg, colour = NA)), "problem", 7.2, 4.75)

# ---------------------------------------------------------------- slide 6: the three surveys
save_fig(plot_surveys(), "surveys", 8.8, 3.25)

# ---------------------------------------------------------------- slide 7: one point's neighbourhood
fy <- processed_csv("yield", "features")
cand <- fy |> filter(label == "local_outlier", n_nb10 >= 15, dist_edge_m > 60) |>
  arrange(yld_vol_dry_nb10_z)   # strongest low outlier: a dip among its neighbours
focal <- cand[1, ]
fx <- focal$x - x0; fyy <- focal$y - y0; win <- 34
nb <- ty |> filter(abs(xr - fx) <= win, abs(yr - fyy) <= win)
circle <- function(r) data.frame(r = r, a = seq(0, 2 * pi, length.out = 200)) |>
  mutate(x = fx + r * cos(a), y = fyy + r * sin(a))
circ <- bind_rows(circle(10), circle(25))
foc_val <- ty$value[ty$point_id == focal$point_id]
put("nb_focal_value", sprintf("%.0f bu/ac", foc_val))
put("nb_median10", sprintf("%.0f bu/ac", focal$yld_vol_dry_nb10_med))
put("nb_n10", comma(focal$n_nb10)); put("nb_n25", comma(focal$n_nb25))
put("nb_z10", sprintf("%.1f", focal$yld_vol_dry_nb10_z))
p <- ggplot() +
  geom_path(data = circ, aes(x, y, group = r), colour = ink, linetype = "22", linewidth = 0.45) +
  geom_point(data = nb[nb$point_id != focal$point_id, ], aes(xr, yr, fill = value),
             shape = 21, colour = bg, stroke = 0.15, size = 1.9) +
  geom_point(data = data.frame(xr = fx, yr = fyy, value = foc_val), aes(xr, yr, fill = value),
             shape = 21, size = 4.8, stroke = 1.6, colour = col_class[["local_outlier"]]) +
  annotate("label", x = fx + c(10, 25) * cos(pi / 4), y = fyy + c(10, 25) * sin(pi / 4),
           label = c("10 m", "25 m"), family = fam, size = 4.2, linewidth = 0, fill = bg,
           label.padding = unit(0.12, "lines"), colour = ink) +
  yield_scale("fill", limits = qv, breaks = c(30, 60, 90, 120)) +
  guides(fill = guide_colourbar(barwidth = unit(3.8, "cm"), barheight = unit(0.32, "cm"), title.position = "top")) +
  coord_equal(xlim = fx + c(-win, win), ylim = fyy + c(-win, win), expand = FALSE) +
  theme_map(13) + theme(legend.position = "top", legend.justification = "left")
save_fig(p, "neighbourhood", 3.2, 3.6)

# ---------------------------------------------------------------- slide 8: spatial folds (yield)
save_fig(plot_folds(), "folds", 7.0, 4.8)

# ---------------------------------------------------------------- results
save_fig(plot_macro_f1(), "macro_f1", 11.8, 3.85)
save_fig(plot_loso(), "loso", 7.3, 4.5)
save_fig(plot_per_class(), "per_class", 7.7, 4.6)
save_fig(plot_confusion(), "confusion_yield", 3.85, 4.6)

# ---------------------------------------------------------------- prediction maps
pred_map <- function(k) {
  pr <- bind_rows(lapply(names(col_model), function(m)
    model_csv(k, m, "predictions") |> transmute(point_id, panel = lab_model[m], label = pred)))
  hdr <- c("Expert labels", lab_model[["rf"]], lab_model[["xgb"]])
  d <- bind_rows(filter(pts, survey == k) |> transmute(point_id, panel = hdr[1], label = as.character(label)),
                 pr) |>
    left_join(filter(pts, survey == k) |> select(point_id, xr, yr), by = "point_id") |>
    mutate(label = factor(label, classes), panel = factor(panel, hdr))
  ggplot(ordered(d), aes(xr, yr, colour = label, size = label)) +
    geom_point() + facet_wrap(~panel, nrow = 1) + scale_bar() + class_scale() +
    map_coord + theme_map(15) + theme(legend.position = "right", panel.spacing.x = unit(1.5, "lines"))
}
for (k in keys) save_fig(pred_map(k), paste0("predictions_", k), 11.8, 4.75)

# ---------------------------------------------------------------- what the models look at
save_fig(plot_importance(), "importance_groups", 7.3, 4.4)

write_numbers()
