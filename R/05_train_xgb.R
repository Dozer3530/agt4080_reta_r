# 05_train_xgb.R - XGBoost with the same nested spatial cross-validation as the RF.
#
# Model settings live in R/learners.R (shared with 04 and 07):
# multi:softprob, eta 0.05, subsample 0.8, colsample_bytree 0.8;
# max_depth {3, 6, 9} x min_child_weight {1, 5, 20, 50} = 12 settings (same budget as RF).
# Number of rounds: each setting is trained once to 800 rounds and scored on the inner
# folds at 50/100/200/400/800 rounds; the rounds are chosen by inner macro F1 like every
# other setting, so test data are never used. Class imbalance: the same weights as RF.
#
# Usage: Rscript R/05_train_xgb.R            # all tasks: em38, veris, yield, loso
#        Rscript R/05_train_xgb.R em38 loso  # selected tasks
# Output: outputs/metrics/<task>_xgb_{predictions,tuning,folds,importance}.csv
#         outputs/models/<task>_xgb.rds  (booster stored as raw bytes; load with xgb.load.raw)

source("R/00_config.R")
source("R/utils.R")
source("R/utils_train.R")
source("R/learners.R")

t_all <- Sys.time()
for (task in task_args()) run_task(task, xgb)
cat(sprintf("\nXGBoost done in %.1f min.\n", as.numeric(difftime(Sys.time(), t_all, units = "mins"))))
