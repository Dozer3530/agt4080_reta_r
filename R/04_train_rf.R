# 04_train_rf.R - Random Forest (ranger) with nested spatial cross-validation.
#
# Model settings live in R/learners.R (shared with 05 and 07):
# 500 trees; mtry {sqrt(p), p/3, p/2} x min.node.size {1, 5, 20, 50} = 12 settings,
# chosen by mean macro F1 over the inner folds, then refit on the outer training set.
# Class imbalance: balanced case weights (same weights as XGBoost).
#
# Usage: Rscript R/04_train_rf.R            # all tasks: em38, veris, yield, loso
#        Rscript R/04_train_rf.R em38 loso  # selected tasks
# Output: outputs/metrics/<task>_rf_{predictions,tuning,folds,importance}.csv
#         outputs/models/<task>_rf.rds

source("R/00_config.R")
source("R/utils.R")
source("R/utils_train.R")
source("R/learners.R")

t_all <- Sys.time()
for (task in task_args()) run_task(task, rf)
cat(sprintf("\nRF done in %.1f min.\n", as.numeric(difftime(Sys.time(), t_all, units = "mins"))))
