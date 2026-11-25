# =====================================================================
# 4-test1996.r : ntree 확인, 최종 모델, 분류 기준(검증 F1 최대), 1996 테스트,
#                seed 안정성, 변수 중요도, 그림, 결과 파일 저장
# 테스트(1996)는 여기서 처음이자 마지막으로 사용한다.
# =====================================================================
if (!exists("fit_rf")) source("analysis/randomforest/1-baseline.r")
library(parallel)

USE_OVERSAMPLING <- FALSE   # 3번 비교 결과 뚜렷한 개선이 없어 미적용
FINAL_SEED <- 99
tune_sum <- read.csv("results/randomforest/2_tune_summary.csv")
best <- lapply(c(basic = "basic", extended = "extended"), function(cond) {
  s <- tune_sum[tune_sum$condition == cond, ]; s[which.max(s$L10), ]
})

# ---------- (1) ntree 확인: 500 vs 1000 (검증, 3 seed 평균) ----------
ntree_chk <- do.call(rbind, lapply(names(best), function(cond) {
  tr <- get_split(cond, "train"); va <- get_split(cond, "valid")
  g <- expand.grid(ntree = c(500, 1000), seed = c(99, 123, 2026))
  do.call(rbind, lapply(seq_len(nrow(g)), function(i) {
    m <- fit_rf(tr$x, tr$y, best[[cond]]$mtry, best[[cond]]$nodesize, g$ntree[i], g$seed[i])
    sc <- rf_score(m, va$x)
    data.frame(condition = cond, ntree = g$ntree[i], seed = g$seed[i],
               t(lifts(sc, va$y01)), AUC = auc_of(sc, va$y01))
  }))
}))
ntree_sum <- aggregate(cbind(L5, L10, L20, AUC) ~ condition + ntree, ntree_chk, mean)
print(ntree_sum, digits = 3)
write.csv(ntree_sum, "results/randomforest/4_ntree_check.csv", row.names = FALSE)
NTREE <- 500   # 1000으로 늘려도 차이가 작으면 500 유지 (결과 확인 후 결정)

# ---------- (2) 최종 모델 + 분류 기준 + 테스트 ----------
final <- list(); perf <- list(); scores <- list()
for (cond in names(best)) {
  tr <- get_split(cond, "train"); va <- get_split(cond, "valid"); te <- get_split(cond, "test")
  m <- fit_rf(tr$x, tr$y, best[[cond]]$mtry, best[[cond]]$nodesize, NTREE, FINAL_SEED)
  final[[cond]] <- m
  sv <- rf_score(m, va$x); st <- rf_score(m, te$x)
  thr <- best_f1_threshold(sv, va$y01)
  scores[[cond]] <- list(valid = sv, test = st, thr = thr)
  for (part in c("valid", "test")) {
    s <- if (part == "valid") sv else st; yy <- if (part == "valid") va$y01 else te$y01
    perf[[paste(cond, part)]] <- cbind(condition = cond, part = part,
      cls_metrics(s, yy, thr), t(lifts(s, yy)), AUC = auc_of(s, yy))
  }
  # 결과 파일 (팀 공통 형식: claim_id, actual, score)
  write.csv(data.frame(claim_id = va$id, actual = va$y01, score = sv),
            sprintf("results/validation/rf_%s.csv", cond), row.names = FALSE)
  write.csv(data.frame(claim_id = te$id, actual = te$y01, score = st),
            sprintf("results/test/rf_%s.csv", cond), row.names = FALSE)
}
perf <- do.call(rbind, perf)
print(perf, digits = 3, row.names = FALSE)
write.csv(perf, "results/randomforest/4_final_performance.csv", row.names = FALSE)
saveRDS(final, "results/randomforest/rf_final_models.rds")

# ---------- (3) seed 안정성 (선택에는 쓰지 않고 참고로만 보고) ----------
stab <- do.call(rbind, lapply(names(best), function(cond) {
  tr <- get_split(cond, "train"); va <- get_split(cond, "valid"); te <- get_split(cond, "test")
  do.call(rbind, lapply(c(99, 123, 2026), function(sd) {
    m <- fit_rf(tr$x, tr$y, best[[cond]]$mtry, best[[cond]]$nodesize, NTREE, sd)
    sv <- rf_score(m, va$x); st <- rf_score(m, te$x); thr <- best_f1_threshold(sv, va$y01)
    data.frame(condition = cond, seed = sd, thr = thr,
               valid_L10 = lifts(sv, va$y01)["L10"], test_L10 = lifts(st, te$y01)["L10"],
               valid_AUC = auc_of(sv, va$y01), test_AUC = auc_of(st, te$y01),
               valid_F1 = cls_metrics(sv, va$y01, thr)$F1, test_F1 = cls_metrics(st, te$y01, thr)$F1)
  }))
}))
print(stab, digits = 3, row.names = FALSE)
write.csv(stab, "results/randomforest/4_seed_stability.csv", row.names = FALSE)

# ---------- (4) 변수 중요도 ----------
# (a) Gini 감소량(randomForest 기본) — 수준이 많은 변수에 유리한 편향이 있음
# (b) 순열 중요도: 1995 검증에서 변수 하나를 섞었을 때 AUC가 얼마나 떨어지나 (5회 평균)
imp_all <- list()
for (cond in names(best)) {
  m <- final[[cond]]; va <- get_split(cond, "valid")
  m_imp <- fit_rf(get_split(cond, "train")$x, get_split(cond, "train")$y,
                  best[[cond]]$mtry, best[[cond]]$nodesize, NTREE, FINAL_SEED, importance = "impurity")
  gini <- m_imp$variable.importance
  base_auc <- auc_of(scores[[cond]]$valid, va$y01)
  perm <- sapply(names(va$x), function(v) {
    mean(sapply(1:5, function(r) {
      set.seed(1000 + r); xx <- va$x; xx[[v]] <- xx[[v]][sample(nrow(xx))]
      base_auc - auc_of(rf_score(m, xx), va$y01)
    }))
  })
  imp_all[[cond]] <- data.frame(condition = cond, variable = names(gini),
                                gini = as.numeric(gini),
                                gini_rel = 100 * as.numeric(gini) / max(gini),
                                perm_auc_drop = as.numeric(perm[names(gini)]))
}
imp_all <- do.call(rbind, imp_all)
write.csv(imp_all, "results/randomforest/4_importance.csv", row.names = FALSE)
for (cond in names(best)) {
  s <- imp_all[imp_all$condition == cond, ]
  cat("\n", cond, "Gini top 8\n"); print(head(s[order(-s$gini), c(2, 4, 5)], 8), digits = 3, row.names = FALSE)
  cat(cond, "Permutation top 8\n"); print(head(s[order(-s$perm_auc_drop), c(2, 4, 5)], 8), digits = 3, row.names = FALSE)
}

# ---------- (5) 그림 (1996 테스트) ----------
cols <- c(basic = "#3B6FB6", extended = "#C8553D")
png("results/figures/rf_roc_test.png", width = 1600, height = 1600, res = 250)
plot(NULL, xlim = c(0, 1), ylim = c(0, 1), xlab = "1 - Specificity (False positive rate)",
     ylab = "Recall (True positive rate)", main = "Random Forest ROC - Test 1996")
abline(0, 1, lty = 2, col = "grey60")
for (cond in names(best)) {
  r <- roc(get_split(cond, "test")$y01, scores[[cond]]$test, quiet = TRUE, direction = "<")
  lines(1 - r$specificities, r$sensitivities, col = cols[cond], lwd = 2)
}
legend("bottomright", bty = "n", lwd = 2, col = cols,
       legend = sprintf("%s (AUC %.3f)", c("Basic", "Extended"),
                        sapply(names(best), function(c) auc_of(scores[[c]]$test, get_split(c, "test")$y01))))
dev.off()

png("results/figures/rf_gain_test.png", width = 1600, height = 1600, res = 250)
pp <- seq(0.01, 1, by = 0.01)
plot(NULL, xlim = c(0, 1), ylim = c(0, 1), xlab = "Share of claims investigated (by score)",
     ylab = "Share of detected fraud captured", main = "Random Forest Cumulative Gains - Test 1996")
abline(0, 1, lty = 2, col = "grey60")
for (cond in names(best)) {
  yy <- get_split(cond, "test")$y01
  g <- sapply(pp, function(p) lift_at(scores[[cond]]$test, yy, p) * p)
  lines(c(0, pp), c(0, g), col = cols[cond], lwd = 2)
}
legend("bottomright", bty = "n", lwd = 2, col = cols, legend = c("Basic", "Extended"))
dev.off()

png("results/figures/rf_importance.png", width = 2400, height = 1500, res = 250)
par(mfrow = c(1, 2), mar = c(4, 11, 3, 1))
for (cond in names(best)) {
  s <- imp_all[imp_all$condition == cond, ]; s <- head(s[order(-s$perm_auc_drop), ], 10)
  barplot(rev(s$perm_auc_drop), names.arg = rev(s$variable), horiz = TRUE, las = 1,
          col = cols[cond], border = NA, cex.names = 0.8, cex.main = 0.95,
          main = paste0(tools::toTitleCase(cond), ": AUC drop, Valid 1995"), xlab = "AUC decrease")
}
dev.off()
cat("완료\n")
