# 07_check_elevation.R - does elevation act as a stand-in for location?
#
# Elevation (Veris `altitude`, yield `elevation_ft`) is a top RF feature. It changes
# smoothly across the field, so it could let a model learn *where* errors were rather
# than *what* an error looks like. Check: refit every outer fold with the settings it
# was tuned to, minus the elevation column, and compare test macro F1. No retuning, so
# the "without" score is a slight underestimate. EM38 and the shared LOSO set have no
# elevation feature.
#
# Output: outputs/metrics/<stem_all>_elevation_check.csv

source("R/00_config.R")
source("R/utils.R")
source("R/utils_train.R")
source("R/learners.R")

checks <- list(veris = "altitude", yield = "elevation_ft")
res <- list()
for (task in names(checks)) {
  tk  <- load_task(task)
  X   <- as.data.frame(tk$df[, setdiff(names(tk$df), meta_cols)])
  y   <- factor(tk$df$label, levels = classes)
  key <- paste(tk$df$survey, tk$df$point_id)
  rows <- function(o, role) {
    s <- tk$splits[tk$splits$outer_fold == o & tk$splits$inner_fold == "none" & tk$splits$role == role, ]
    match(paste(s$survey, s$point_id), key)
  }
  Xd <- X[, setdiff(names(X), checks[[task]])]
  for (m in names(learners)) {
    L <- learners[[m]]
    fd <- read_csv(file.path(paths$metrics, sprintf("%s_%s_folds.csv", tk$stem, m)),
                   show_col_types = FALSE, col_types = cols(outer_fold = "c"))
    pr <- read_csv(file.path(paths$metrics, sprintf("%s_%s_predictions.csv", tk$stem, m)),
                   show_col_types = FALSE)
    truth <- c(); pred <- c()
    for (i in seq_len(nrow(fd))) {
      o <- fd$outer_fold[i]
      params <- as.list(fd[i, intersect(names(fd), c("mtry", "min.node.size", "max_depth",
                                                     "min_child_weight", "nrounds"))])
      if (m == "rf") params$mtry <- min(params$mtry, ncol(Xd))
      tr <- rows(o, "train"); te <- rows(o, "test")
      fit <- L$fit(Xd[tr, ], y[tr], class_weights(y[tr]), params)
      truth <- c(truth, as.character(y[te]))
      pred  <- c(pred, argmax_class(prob_matrix(L$predict(fit, Xd[te, ], NULL))))
    }
    res[[paste(task, m)]] <- data.frame(
      task = task, model = m, dropped = checks[[task]],
      macro_f1_with = macro_f1(pr$truth, pr$pred), macro_f1_without = macro_f1(truth, pred))
    cat(sprintf("%-6s %-4s with %s: %.3f | without: %.3f\n", task, m, checks[[task]],
                macro_f1(pr$truth, pr$pred), macro_f1(truth, pred)))
  }
}
out <- bind_rows(res) |> mutate(change = macro_f1_without - macro_f1_with)
write_csv(out, file.path(paths$metrics, paste0(stem_all, "_elevation_check.csv")))
print(as.data.frame(out |> mutate(across(where(is.numeric), ~ round(.x, 3)))), row.names = FALSE)
