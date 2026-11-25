# =====================================================================
# 2-tune.r : mtry x nodesize 튜닝 (Basic, Extended 각각, seed 99·123·2026 평균)
# 기준: 1995 검증 상위 10% Lift (보조: 5%·20% Lift, AUC)
# =====================================================================
if (!exists("fit_rf")) source("analysis/randomforest/1-baseline.r")
library(parallel)

mtry_grid     <- c(2, 3, 4, 6, 9, 14)
nodesize_grid <- c(1, 5, 10, 25, 50)
seeds         <- c(99, 123, 2026)
NTREE         <- 500
n_cores       <- max(1, detectCores() - 0)

tune_one <- function(cond, train_x, train_y, label) {
  va <- get_split(cond, "valid")
  grid <- expand.grid(mtry = mtry_grid, nodesize = nodesize_grid, seed = seeds)
  res <- lapply(seq_len(nrow(grid)), function(i) {
    g <- grid[i, ]
    m <- fit_rf(train_x, train_y, g$mtry, g$nodesize, NTREE, g$seed)
    sc <- rf_score(m, va$x)
    data.frame(condition = cond, train = label, g, t(lifts(sc, va$y01)),
               AUC = auc_of(sc, va$y01))
  })
  do.call(rbind, res)
}
summarise_tune <- function(raw) {
  agg <- aggregate(cbind(L5, L10, L20, AUC) ~ condition + train + mtry + nodesize,
                   data = raw, FUN = mean)
  sdv <- aggregate(L10 ~ condition + train + mtry + nodesize, data = raw, FUN = sd)
  agg$L10_sd <- sdv$L10
  agg[order(agg$condition, -agg$L10), ]
}

if (sys.nframe() == 0 || isTRUE(getOption("rf_run_all"))) {
  raw <- list()
  for (cond in c("basic", "extended")) {
    tr <- get_split(cond, "train")
    raw[[cond]] <- tune_one(cond, tr$x, tr$y, "original")
    cat(cond, "done\n")
  }
  raw <- do.call(rbind, raw)
  write.csv(raw, "results/randomforest/2_tune_raw.csv", row.names = FALSE)
  tune_sum <- summarise_tune(raw)
  write.csv(tune_sum, "results/randomforest/2_tune_summary.csv", row.names = FALSE)
  for (cond in c("basic", "extended")) {
    cat("\n=====", cond, "상위 8개 =====\n")
    print(head(tune_sum[tune_sum$condition == cond, ], 8), digits = 3, row.names = FALSE)
  }
}
