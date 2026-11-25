# =====================================================================
# 3-oversampling.r : 랜덤 오버샘플링 비교 (학습 데이터에만 적용)
# 각 조건에서 2번 튜닝으로 고른 mtry를 고정하고 nodesize를 다시 비교
# 사기 행을 복원추출해 정상:사기 = 5,733:5,733, 검증 비율은 그대로
# seed 99·123·2026 (오버샘플링 추출과 나무 학습에 같은 seed 사용)
# =====================================================================
if (!exists("fit_rf")) source("analysis/randomforest/1-baseline.r")
library(parallel)

tune_sum <- read.csv("results/randomforest/2_tune_summary.csv")
pick_best <- function(cond) {
  s <- tune_sum[tune_sum$condition == cond, ]
  s[which.max(s$L10), ]
}

if (sys.nframe() == 0 || isTRUE(getOption("rf_run_all"))) {
  seeds <- c(99, 123, 2026); nodesize_grid <- c(1, 5, 10, 25, 50)
  out <- list()
  for (cond in c("basic", "extended")) {
    best <- pick_best(cond)
    tr <- get_split(cond, "train"); va <- get_split(cond, "valid")
    grid <- expand.grid(nodesize = nodesize_grid, seed = seeds)
    res <- lapply(seq_len(nrow(grid)), function(i) {
      g <- grid[i, ]
      os <- oversample(tr$x, tr$y, g$seed)
      m  <- fit_rf(os$x, os$y, best$mtry, g$nodesize, 500, g$seed)
      sc <- rf_score(m, va$x)
      data.frame(condition = cond, train = "oversampled", mtry = best$mtry, g,
                 t(lifts(sc, va$y01)), AUC = auc_of(sc, va$y01))
    })
    out[[cond]] <- do.call(rbind, res)
  }
  raw <- do.call(rbind, out)
  write.csv(raw, "results/randomforest/3_oversampling_raw.csv", row.names = FALSE)
  agg <- aggregate(cbind(L5, L10, L20, AUC) ~ condition + mtry + nodesize, data = raw, FUN = mean)
  agg$L10_min <- aggregate(L10 ~ condition + mtry + nodesize, data = raw, FUN = min)$L10
  agg$L10_max <- aggregate(L10 ~ condition + mtry + nodesize, data = raw, FUN = max)$L10
  agg <- agg[order(agg$condition, -agg$L10), ]
  write.csv(agg, "results/randomforest/3_oversampling_summary.csv", row.names = FALSE)
  print(agg, digits = 3, row.names = FALSE)
  cat("\n원본 학습 최고 설정:\n"); print(rbind(pick_best("basic"), pick_best("extended")), digits = 3)
}
