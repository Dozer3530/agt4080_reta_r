# utils_train.R - the nested cross-validation loop shared by RF (04) and XGBoost (05).
# Both models go through exactly the same tasks, folds, features, class weights, tuning
# rule (best mean inner macro F1) and output files; only the learner's fit/predict differ.
#
# Tasks: "em38", "veris", "yield" (5-fold spatial blocks within the survey) and
#        "loso" (leave-one-sensor-out on the shared feature set).

meta_cols <- c("survey", "point_id", "x", "y", "label")

load_task <- function(task) {
  if (task == "loso") {
    df <- bind_rows(lapply(names(surveys), function(k) read_csv(
      file.path(paths$processed, paste0(stem(k), "_features_loso.csv")), show_col_types = FALSE)))
    sp <- read_csv(file.path(paths$processed, paste0(stem_all, "_loso_splits.csv")),
                   col_types = cols(.default = "c", point_id = "i"))
    tstem <- paste0(stem_all, "_loso")
  } else {
    df <- read_csv(file.path(paths$processed, paste0(stem(task), "_features.csv")), show_col_types = FALSE)
    df$survey <- task
    sp <- read_csv(file.path(paths$processed, paste0(stem(task), "_splits.csv")),
                   col_types = cols(.default = "c", point_id = "i"))
    sp$survey <- task
    sp$inner_fold[sp$inner_fold == "0"] <- "none"   # same marker as LOSO for the outer level
    tstem <- stem(task)
  }
  list(name = task, stem = tstem, df = df, splits = sp)
}

# Balanced weights: every class gets the same total weight. With `group` (LOSO: survey),
# every survey x class cell gets the same total, so the 34k-point yield survey doesn't dominate.
class_weights <- function(y, group = NULL) {
  cell <- if (is.null(group)) as.character(y) else paste(group, y)
  n_cell <- table(cell)
  length(y) / (length(n_cell) * as.numeric(n_cell[cell]))
}

macro_f1 <- function(truth, pred) {
  mean(vapply(classes, function(cl) {
    tp <- sum(pred == cl & truth == cl)
    fp <- sum(pred == cl & truth != cl)
    fn <- sum(pred != cl & truth == cl)
    if (tp == 0) 0 else 2 * tp / (2 * tp + fp + fn)
  }, numeric(1)))
}

# Probability matrix with one column per class, in `classes` order
prob_matrix <- function(p) {
  p <- as.matrix(p)
  if (is.null(colnames(p))) colnames(p) <- classes
  out <- matrix(0, nrow(p), length(classes), dimnames = list(NULL, classes))
  out[, intersect(classes, colnames(p))] <- p[, intersect(classes, colnames(p))]
  out
}
argmax_class <- function(p) classes[max.col(p, ties.method = "first")]

# A learner is a list with:
#   name, grid(p)        settings to try (data.frame); p = number of features
#   subgrid              optional settings scored from ONE fit (xgboost: nrounds checkpoints)
#   fit(X, y, w, params) params = one grid row (+ subgrid value for refits)
#   predict(fit, X, sub) class probabilities; `sub` = subgrid row, or NULL
#   importance(fit), serialize(fit)
run_task <- function(task, learner) {
  tk <- load_task(task)
  X  <- as.data.frame(tk$df[, setdiff(names(tk$df), meta_cols)])
  y  <- factor(tk$df$label, levels = classes)
  grp <- if (task == "loso") tk$df$survey else NULL
  key <- paste(tk$df$survey, tk$df$point_id)
  rows <- function(o, i, role) {
    s <- tk$splits[tk$splits$outer_fold == o & tk$splits$inner_fold == i & tk$splits$role == role, ]
    match(paste(s$survey, s$point_id), key)
  }
  wts  <- function(r) class_weights(y[r], grp[r])
  grid <- learner$grid(ncol(X))
  sub  <- if (is.null(learner$subgrid)) NULL else learner$subgrid
  # Every setting scored: grid row gi[r] combined with subgrid row si[r]
  if (is.null(sub)) {
    full <- grid; gi <- seq_len(nrow(grid)); si <- rep(1L, nrow(grid))
  } else {
    ix <- expand.grid(s = seq_len(nrow(sub)), g = seq_len(nrow(grid)))
    full <- cbind(grid[ix$g, , drop = FALSE], sub[ix$s, , drop = FALSE]); rownames(full) <- NULL
    gi <- ix$g; si <- ix$s
  }
  cat(sprintf("\n== %s | %s | %d points, %d features, %d settings\n",
              tk$stem, learner$name, nrow(X), ncol(X), nrow(full)))

  preds <- list(); tuning <- list(); folds <- list(); chosen <- list()
  for (o in unique(tk$splits$outer_fold)) {
    t0 <- Sys.time()
    inner <- setdiff(unique(tk$splits$inner_fold[tk$splits$outer_fold == o]), "none")
    scores <- matrix(NA_real_, nrow(full), length(inner), dimnames = list(NULL, inner))
    for (j in inner) {
      tr <- rows(o, j, "train"); va <- rows(o, j, "valid")
      for (g in seq_len(nrow(grid))) {
        fit <- learner$fit(X[tr, ], y[tr], wts(tr), as.list(grid[g, , drop = FALSE]))
        for (r in which(gi == g)) {
          s_par <- if (is.null(sub)) NULL else as.list(sub[si[r], , drop = FALSE])
          scores[r, j] <- macro_f1(y[va], argmax_class(learner$predict(fit, X[va, ], s_par)))
        }
      }
    }
    best   <- which.max(rowMeans(scores))
    params <- as.list(full[best, , drop = FALSE])
    chosen[[o]] <- params

    tr <- rows(o, "none", "train"); te <- rows(o, "none", "test")
    fit <- learner$fit(X[tr, ], y[tr], wts(tr), params)
    p <- prob_matrix(learner$predict(fit, X[te, ], NULL))
    pred <- argmax_class(p)
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

    preds[[o]] <- data.frame(survey = tk$df$survey[te], point_id = tk$df$point_id[te],
                             outer_fold = o, truth = as.character(y[te]), pred = pred,
                             setNames(as.data.frame(p), paste0("prob_", classes)))
    tuning[[o]] <- data.frame(outer_fold = o, full, setNames(as.data.frame(scores), paste0("inner_", inner)),
                              inner_macro_f1 = rowMeans(scores), chosen = seq_len(nrow(full)) == best)
    f1 <- macro_f1(y[te], pred)
    folds[[o]] <- data.frame(outer_fold = o, as.data.frame(params), n_train = length(tr),
                             n_test = length(te), inner_macro_f1 = max(rowMeans(scores)),
                             test_macro_f1 = round(f1, 4), seconds = round(secs))
    cat(sprintf("  fold %-6s %s | inner F1 %.3f | test F1 %.3f | %4.0f s\n", o,
                paste(names(params), unlist(params), sep = "=", collapse = " "),
                max(rowMeans(scores)), f1, secs))
  }

  P <- bind_rows(preds)
  cat(sprintf("  pooled test macro F1: %.3f\n", macro_f1(P$truth, P$pred)))

  # Final model on all points of the task, with the setting chosen most often across folds
  final_params <- vote_params(chosen)
  fit <- learner$fit(X, y, wts(seq_len(nrow(X))), final_params, final = TRUE)
  imp <- learner$importance(fit)
  saveRDS(list(model = learner$serialize(fit), learner = learner$name, task = task,
               features = names(X), classes = classes, params = final_params,
               trained_on = nrow(X), created = Sys.time(),
               versions = sapply(c("ranger", "xgboost", "sf"), function(p) as.character(packageVersion(p)))),
          file.path(paths$models, sprintf("%s_%s.rds", tk$stem, learner$name)))

  out <- function(x, what) write_csv(x, file.path(paths$metrics, sprintf("%s_%s_%s.csv", tk$stem, learner$name, what)))
  out(P, "predictions"); out(bind_rows(tuning), "tuning"); out(bind_rows(folds), "folds"); out(imp, "importance")
  cat(sprintf("  final model: %s | top features: %s\n",
              paste(names(final_params), unlist(final_params), sep = "=", collapse = " "),
              paste(head(imp$feature, 5), collapse = ", ")))
  invisible(P)
}

# Most common setting across outer folds (ties: the earliest fold's choice)
vote_params <- function(chosen) {
  keys <- vapply(chosen, function(p) paste(unlist(p), collapse = "|"), character(1))
  chosen[[match(names(which.max(table(factor(keys, levels = unique(keys))))), keys)]]
}

task_args <- function() {
  a <- commandArgs(trailingOnly = TRUE)
  if (length(a)) a else c(names(surveys), "loso")
}
