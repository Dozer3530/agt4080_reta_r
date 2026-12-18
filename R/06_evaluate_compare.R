# 06_evaluate_compare.R - score and compare RF and XGBoost from the saved test predictions.
#
# Every point is scored once per protocol, by a model that never saw its block (spatial
# folds) or its sensor (leave-one-sensor-out). Nothing is retrained here.
#
# Metrics: per-class precision / recall / F1, confusion matrix, macro F1 (headline),
# balanced accuracy, clean-vs-any-error precision / recall, macro F1 per fold.
# RF vs XGBoost: paired fold differences (Wilcoxon signed-rank over the 15 spatial folds)
# and McNemar's exact test on the points one model gets right and the other wrong.
#
# Output (outputs/metrics): <stem_all>_metrics_summary.csv, _metrics_per_class.csv,
#   _confusion.csv, _fold_scores.csv, _rf_vs_xgb.csv
# Output (outputs/figures): <stem_all>_macro_f1.png, _per_class_f1.png, _confusion.png,
#   _importance.png

source("R/00_config.R")
source("R/utils.R")
source("R/utils_train.R")
suppressPackageStartupMessages(library(ggplot2))

tasks  <- c(names(surveys), "loso")
models <- c(rf = "Random Forest", xgb = "XGBoost")
task_label <- c(em38 = "EM38", veris = "Veris", yield = "Yield", loso = "Leave-one-sensor-out")
class_label <- c(clean = "Clean", operational_error = "Operational error", local_outlier = "Local outlier")
task_stem   <- function(t) if (t == "loso") paste0(stem_all, "_loso") else stem(t)
metric_file <- function(t, m, what) file.path(paths$metrics, sprintf("%s_%s_%s.csv", task_stem(t), m, what))

read_all <- function(what) bind_rows(lapply(tasks, function(t) bind_rows(lapply(names(models), function(m) {
  f <- metric_file(t, m, what)
  if (!file.exists(f)) stop("Missing ", f, " - run R/04_train_rf.R and R/05_train_xgb.R first.")
  x <- read_csv(f, show_col_types = FALSE)
  if ("outer_fold" %in% names(x)) x$outer_fold <- as.character(x$outer_fold)
  mutate(x, task = t, model = m)
}))))

P <- read_all("predictions")

# ---------------------------------------------------------------- metrics
per_class <- function(truth, pred) {
  bind_rows(lapply(classes, function(cl) {
    tp <- sum(pred == cl & truth == cl); fp <- sum(pred == cl & truth != cl)
    fn <- sum(pred != cl & truth == cl)
    data.frame(class = cl,
               precision = if (tp + fp > 0) tp / (tp + fp) else NA_real_,
               recall = tp / (tp + fn),
               f1 = if (tp == 0) 0 else 2 * tp / (2 * tp + fp + fn),
               support = tp + fn)
  }))
}
pc <- P |> group_by(task, model) |> group_modify(~ per_class(.x$truth, .x$pred)) |> ungroup()

folds_df <- P |> group_by(task, model, outer_fold) |>
  summarise(macro_f1 = macro_f1(truth, pred), n_test = n(), .groups = "drop")

summary_df <- P |> group_by(task, model) |> summarise(
  n = n(),
  macro_f1 = macro_f1(truth, pred),
  balanced_accuracy = mean(vapply(classes, function(cl) mean(pred[truth == cl] == cl), numeric(1))),
  accuracy = mean(pred == truth),
  error_precision = sum(pred != "clean" & truth != "clean") / sum(pred != "clean"),
  error_recall    = sum(pred != "clean" & truth != "clean") / sum(truth != "clean"),
  .groups = "drop") |>
  mutate(error_f1 = 2 * error_precision * error_recall / (error_precision + error_recall)) |>
  left_join(folds_df |> group_by(task, model) |>
              summarise(fold_f1_mean = mean(macro_f1), fold_f1_sd = sd(macro_f1), .groups = "drop"),
            by = c("task", "model")) |>
  arrange(match(task, tasks), model)

conf <- expand.grid(task = tasks, model = names(models), truth = classes, pred = classes,
                    stringsAsFactors = FALSE) |>
  left_join(count(P, task, model, truth, pred, name = "n"), by = c("task", "model", "truth", "pred")) |>
  mutate(n = coalesce(n, 0L)) |>
  group_by(task, model, truth) |> mutate(row_pct = 100 * n / sum(n)) |> ungroup()

# ---------------------------------------------------------------- RF vs XGBoost
wide <- inner_join(
  P |> filter(model == "rf")  |> select(task, survey, point_id, truth, pred_rf = pred),
  P |> filter(model == "xgb") |> select(task, survey, point_id, pred_xgb = pred),
  by = c("task", "survey", "point_id"))

fold_pair <- function(t) {
  fr <- folds_df |> filter(task %in% t, model == "rf")  |> arrange(task, outer_fold)
  fx <- folds_df |> filter(task %in% t, model == "xgb") |> arrange(task, outer_fold)
  stopifnot(identical(paste(fr$task, fr$outer_fold), paste(fx$task, fx$outer_fold)))
  list(rf = fr$macro_f1, xgb = fx$macro_f1)
}

cmp <- bind_rows(lapply(tasks, function(t) {
  w <- wide[wide$task == t, ]
  b <- sum(w$pred_rf == w$truth & w$pred_xgb != w$truth)   # only RF right
  c <- sum(w$pred_rf != w$truth & w$pred_xgb == w$truth)   # only XGBoost right
  fp <- fold_pair(t)
  s <- summary_df[summary_df$task == t, ]
  data.frame(comparison = task_label[[t]],
             rf_macro_f1 = s$macro_f1[s$model == "rf"], xgb_macro_f1 = s$macro_f1[s$model == "xgb"],
             diff_xgb_minus_rf = s$macro_f1[s$model == "xgb"] - s$macro_f1[s$model == "rf"],
             folds = length(fp$rf), folds_xgb_better = sum(fp$xgb > fp$rf),
             only_rf_right = b, only_xgb_right = c,
             mcnemar_p = if (b + c > 0) binom.test(b, b + c, 0.5)$p.value else 1,
             wilcoxon_p = NA_real_)
}))
fp <- fold_pair(setdiff(tasks, "loso"))
wt <- suppressWarnings(wilcox.test(fp$xgb, fp$rf, paired = TRUE))
cmp <- bind_rows(cmp, data.frame(
  comparison = "All 15 spatial folds", rf_macro_f1 = mean(fp$rf), xgb_macro_f1 = mean(fp$xgb),
  diff_xgb_minus_rf = mean(fp$xgb - fp$rf), folds = length(fp$rf),
  folds_xgb_better = sum(fp$xgb > fp$rf), only_rf_right = NA, only_xgb_right = NA,
  mcnemar_p = NA, wilcoxon_p = wt$p.value))

out <- function(x, what) write_csv(x, file.path(paths$metrics, paste0(stem_all, "_", what, ".csv")))
out(summary_df, "metrics_summary"); out(pc, "metrics_per_class"); out(conf, "confusion")
out(folds_df, "fold_scores"); out(cmp, "rf_vs_xgb")

# ---------------------------------------------------------------- console report
r3 <- function(x) sprintf("%.3f", x)
cat("== Pooled test macro F1 per task and model\n")
print(as.data.frame(summary_df |> transmute(
  task = task_label[task], model = models[model], macro_f1 = r3(macro_f1),
  fold_mean_sd = sprintf("%.3f +/- %.3f", fold_f1_mean, fold_f1_sd),
  balanced_acc = r3(balanced_accuracy), error_precision = r3(error_precision),
  error_recall = r3(error_recall))), row.names = FALSE)

cat("\n== Per-class F1 (RF / XGBoost)\n")
pcw <- merge(pc[pc$model == "rf", c("task", "class", "f1", "support")],
             pc[pc$model == "xgb", c("task", "class", "f1")], by = c("task", "class"), suffixes = c("_rf", "_xgb"))
pcw <- pcw[order(match(pcw$task, tasks), match(pcw$class, classes)), ]
print(data.frame(task = task_label[pcw$task], class = pcw$class, support = pcw$support,
                 f1_rf = r3(pcw$f1_rf), f1_xgb = r3(pcw$f1_xgb)), row.names = FALSE)

cat("\n== RF vs XGBoost\n")
print(cmp |> mutate(across(c(rf_macro_f1, xgb_macro_f1, diff_xgb_minus_rf), ~ round(.x, 3)),
                    across(c(mcnemar_p, wilcoxon_p), ~ signif(.x, 2))), row.names = FALSE)

# ---------------------------------------------------------------- figures
ink <- "#0b0b0b"; ink2 <- "#52514e"; grid_col <- "#e1e0d9"; surface <- "#fcfcfb"
model_cols <- c(rf = "#2a78d6", xgb = "#eb6834")    # categorical slots 1-2 (validated)
theme_fig <- theme_minimal(base_size = 10) +
  theme(plot.background = element_rect(fill = surface, colour = NA),
        panel.grid.major = element_line(colour = grid_col, linewidth = 0.25),
        panel.grid.minor = element_blank(),
        text = element_text(colour = ink), axis.text = element_text(colour = ink2),
        strip.text = element_text(face = "bold", colour = ink), legend.position = "top")
fig <- function(p, what, w, h) ggsave(file.path(paths$figures, paste0(stem_all, "_", what, ".png")),
                                      p, width = w, height = h, dpi = 150)
tf <- function(x) factor(task_label[x], task_label[tasks])
dodge <- position_dodge(width = 0.8)

# 1. Headline: pooled macro F1 (bars, labelled) with each fold's score (dots)
s1 <- summary_df |> mutate(task = tf(task))
f1d <- folds_df |> mutate(task = tf(task))
fig(ggplot(s1, aes(task, macro_f1, fill = model)) +
      geom_col(position = dodge, width = 0.74, colour = surface, linewidth = 0.6) +
      geom_point(data = f1d, aes(task, macro_f1, group = model), position = dodge,
                 colour = ink, fill = surface, shape = 21, size = 1.6, stroke = 0.4) +
      geom_text(aes(label = sprintf("%.3f", macro_f1), y = 0.03), position = dodge,
                vjust = 0, colour = "#ffffff", size = 3, fontface = "bold") +   # inside the bar base
      scale_fill_manual(values = model_cols, labels = models, name = NULL) +
      scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.02))) +
      labs(x = NULL, y = "Macro F1 (test)", title = "RF vs XGBoost: macro F1 on held-out blocks / sensors",
           subtitle = "Bars: all test points pooled. Dots: each outer fold.") + theme_fig,
    "macro_f1", 8, 4.6)

# 2. Per-class F1
fig(ggplot(pc |> mutate(task = tf(task), class = factor(class_label[class], class_label)),
           aes(class, f1, fill = model)) +
      geom_col(position = dodge, width = 0.74, colour = surface, linewidth = 0.6) +
      facet_wrap(~task, nrow = 1) +
      scale_fill_manual(values = model_cols, labels = models, name = NULL) +
      scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.02))) +
      labs(x = NULL, y = "F1 (test)", title = "F1 by class") + theme_fig +
      theme(axis.text.x = element_text(angle = 30, hjust = 1)),
    "per_class_f1", 10, 4.4)

# 3. Confusion matrices: row % (= recall per true class) with counts
cf <- conf |> mutate(task = tf(task), model = factor(models[model], models),
                     truth = factor(class_label[truth], rev(class_label)),
                     pred = factor(class_label[pred], class_label),
                     lab = sprintf("%.0f%%\n(%s)", row_pct, formatC(n, big.mark = ",", format = "d")))
fig(ggplot(cf, aes(pred, truth, fill = row_pct)) +
      geom_tile(colour = surface, linewidth = 0.8) +
      geom_text(aes(label = lab, colour = row_pct > 55), size = 2.5, lineheight = 0.9) +
      scale_colour_manual(values = c(`TRUE` = "#ffffff", `FALSE` = ink), guide = "none") +
      scale_fill_gradient(low = "#cde2fb", high = "#104281", limits = c(0, 100), name = "% of true class") +
      facet_grid(model ~ task) +
      labs(x = "Predicted", y = "True", title = "Confusion matrices (test points, all folds pooled)") +
      theme_fig + theme(axis.text.x = element_text(angle = 30, hjust = 1), panel.grid = element_blank()),
    "confusion", 11, 5.6)

# 4. Feature importance: top 10 per task and model, as % of that model's total
imp <- read_all("importance") |> group_by(task, model) |>
  mutate(share = 100 * importance / sum(pmax(importance, 0))) |>
  slice_max(share, n = 10, with_ties = FALSE) |> ungroup() |>
  mutate(task = tf(task), model = factor(models[model], models),
         key = paste(feature, task, model, sep = "___"),
         key = reorder(key, share))
fig(ggplot(imp, aes(share, key, fill = model)) +
      geom_col(width = 0.7, show.legend = FALSE) +
      facet_wrap(model ~ task, scales = "free_y", nrow = 2) +
      scale_y_discrete(labels = function(x) sub("___.*", "", x)) +
      scale_fill_manual(values = setNames(unname(model_cols), models)) +
      labs(x = "Share of importance (%) - RF: permutation, XGBoost: gain", y = NULL,
           title = "Top 10 features per final model") + theme_fig,
    "importance", 13, 7)

cat("\nWrote 5 metric tables and 4 figures.\n")
