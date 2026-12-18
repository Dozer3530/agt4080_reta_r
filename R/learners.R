# learners.R - the two models, defined once and used by 04, 05 and 07.
# Same interface for both (see run_task() in utils_train.R).

suppressPackageStartupMessages({
  library(ranger)
  library(xgboost)
})

# Random Forest: 500 trees; mtry {sqrt(p), p/3, p/2} x min.node.size {1, 5, 20, 50} = 12 settings
rf <- list(
  name = "rf",
  grid = function(p) expand.grid(mtry = unique(pmax(1, floor(c(sqrt(p), p / 3, p / 2)))),
                                 min.node.size = c(1, 5, 20, 50)),
  fit = function(X, y, w, params, final = FALSE) {
    ranger(x = X, y = y, num.trees = 500, mtry = params$mtry,
           min.node.size = params$min.node.size, case.weights = w, probability = TRUE,
           importance = if (final) "permutation" else "none",
           num.threads = n_threads, seed = seed)
  },
  predict = function(fit, X, sub) predict(fit, X, num.threads = n_threads)$predictions,
  importance = function(fit) {
    v <- sort(fit$variable.importance, decreasing = TRUE)
    data.frame(feature = names(v), importance = unname(v), type = "permutation (OOB accuracy loss)")
  },
  serialize = function(fit) fit
)

# XGBoost: eta 0.05, subsample 0.8, colsample_bytree 0.8;
# max_depth {3, 6, 9} x min_child_weight {1, 5, 20, 50} = 12 settings.
# Rounds: trained once to 800 and scored at 50/100/200/400/800 on the inner folds.
xgb_base <- list(objective = "multi:softprob", num_class = length(classes), eta = 0.05,
                 subsample = 0.8, colsample_bytree = 0.8, tree_method = "hist",
                 nthread = n_threads, seed = seed)
xgb_rounds <- c(50, 100, 200, 400, 800)

dmat <- function(X, y = NULL, w = NULL) {
  xgb.DMatrix(as.matrix(X), label = if (!is.null(y)) as.integer(y) - 1L,
              weight = w, nthread = n_threads)
}

xgb <- list(
  name = "xgb",
  grid = function(p) expand.grid(max_depth = c(3, 6, 9), min_child_weight = c(1, 5, 20, 50)),
  subgrid = data.frame(nrounds = xgb_rounds),
  fit = function(X, y, w, params, final = FALSE) {
    n <- if (is.null(params$nrounds)) max(xgb_rounds) else params$nrounds   # tuning: train to 800
    m <- xgb.train(modifyList(xgb_base, params[c("max_depth", "min_child_weight")]),
                   dmat(X, y, w), nrounds = n, verbose = 0)
    list(model = m, n = n)
  },
  predict = function(fit, X, sub) {
    use <- if (is.null(sub)) fit$n else sub$nrounds
    p <- predict(fit$model, dmat(X), iterationrange = c(1, use))
    colnames(p) <- classes
    p
  },
  importance = function(fit) {
    imp <- xgb.importance(model = fit$model)
    data.frame(feature = imp$Feature, importance = imp$Gain, type = "gain")
  },
  serialize = function(fit) xgb.save.raw(fit$model)
)

learners <- list(rf = rf, xgb = xgb)
