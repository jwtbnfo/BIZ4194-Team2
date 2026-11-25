# =====================================================================
# 1-baseline.r : 공통 함수 + 기본 랜덤포레스트 (수업 기본 설정, 다수결)
# 작업 폴더: 저장소 루트 (BIZ4194-Team2)
# =====================================================================
suppressPackageStartupMessages({
  library(ranger)
  library(pROC)
})
N_THREADS <- max(1, parallel::detectCores())

dat <- readRDS("src/processed/preprocessed_claims.rds")
dir.create("results/randomforest", recursive = TRUE, showWarnings = FALSE)

# ---------- 데이터 꺼내기 ----------
# 랜덤포레스트는 나무 모델이라 범주형을 그대로 쓸 수 있어 x_factor 사용
get_split <- function(cond, part) {
  s <- dat[[cond]][[part]]
  list(x = s$x_factor, y = s$y, y01 = s$y_numeric, id = s$id)
}

# ---------- 랜덤 오버샘플링 (학습 데이터만) ----------
oversample <- function(x, y, seed) {
  set.seed(seed)
  idx1 <- which(y == "1"); idx0 <- which(y == "0")
  add  <- sample(idx1, length(idx0) - length(idx1), replace = TRUE)
  idx  <- c(idx0, idx1, add)
  list(x = x[idx, , drop = FALSE], y = y[idx])
}

# ---------- 학습 + 점수 ----------
# ranger 패키지 (randomForest와 같은 알고리즘, 다중 코어로 빠름)
# probability = TRUE : 각 나무의 잎에 있는 사기 비율을 ntree개 나무에 걸쳐 평균 = 사기 점수
# respect.unordered.factors = "order" : 범주형 변수를 사기 비율 순으로 정렬해 최적 분할
#   (기본값 "ignore"는 범주 번호에 없는 순서를 매기므로 쓰지 않음)
# nodesize = 잎(끝마디)의 최소 크기(min.node.size)
fit_rf <- function(x, y, mtry, nodesize, ntree = 500, seed = 99, importance = "none") {
  ranger(x = x, y = y, num.trees = ntree, mtry = mtry, min.node.size = nodesize,
         probability = TRUE, respect.unordered.factors = "order",
         importance = importance, seed = seed, num.threads = N_THREADS)
}
rf_score <- function(model, x) predict(model, data = x, num.threads = N_THREADS)$predictions[, "1"]

# ---------- Lift (상위 p% 경계 동점은 기대값으로 처리) ----------
lift_at <- function(score, y01, p) {
  n <- length(score); m <- p * n            # 고를 건수(소수 허용)
  o <- order(-score); s <- score[o]; yy <- y01[o]
  cut <- s[ceiling(m)]                       # 경계 점수
  above <- s > cut; tie <- s == cut
  need <- m - sum(above)                     # 경계 동점에서 더 골라야 할 건수
  exp_hits <- sum(yy[above]) + need * mean(yy[tie])
  (exp_hits / m) / mean(y01)
}
lifts <- function(score, y01) c(L5 = lift_at(score, y01, .05),
                                L10 = lift_at(score, y01, .10),
                                L20 = lift_at(score, y01, .20))
auc_of <- function(score, y01) as.numeric(auc(roc(y01, score, quiet = TRUE, direction = "<")))

# ---------- 분류 지표 ----------
cls_metrics <- function(score, y01, thr) {
  pred <- as.integer(score >= thr)
  TP <- sum(pred == 1 & y01 == 1); FP <- sum(pred == 1 & y01 == 0)
  FN <- sum(pred == 0 & y01 == 1); TN <- sum(pred == 0 & y01 == 0)
  rec <- TP / (TP + FN); spe <- TN / (TN + FP)
  pre <- ifelse(TP + FP == 0, 0, TP / (TP + FP))
  f1  <- ifelse(pre + rec == 0, 0, 2 * pre * rec / (pre + rec))
  data.frame(threshold = thr, Accuracy = (TP + TN) / length(y01), Recall = rec,
             Specificity = spe, Precision = pre, F1 = f1, BalancedAcc = (rec + spe) / 2,
             Flagged = TP + FP, TP = TP, FP = FP, FN = FN, TN = TN)
}
# 검증 F1이 가장 높은 분류 기준 (실제로 나온 점수 값을 후보로)
best_f1_threshold <- function(score, y01) {
  cand <- sort(unique(score))
  f1 <- sapply(cand, function(t) cls_metrics(score, y01, t)$F1)
  cand[which.max(f1)]
}

# =====================================================================
# 기본 모델: 수업 기본값과 같은 설정 (ntree 500, mtry = floor(sqrt(p)), nodesize 1)
#            0.5 다수결로 분류
# =====================================================================
if (sys.nframe() == 0 || isTRUE(getOption("rf_run_all"))) {
  base_res <- list()
  for (cond in c("basic", "extended")) {
    tr <- get_split(cond, "train"); va <- get_split(cond, "valid")
    p <- ncol(tr$x)
    m <- fit_rf(tr$x, tr$y, mtry = floor(sqrt(p)), nodesize = 1, seed = 99)
    sc <- rf_score(m, va$x)
    r <- cbind(condition = cond, mtry = floor(sqrt(p)),
               cls_metrics(sc, va$y01, 0.5),
               t(lifts(sc, va$y01)), AUC = auc_of(sc, va$y01))
    base_res[[cond]] <- r
  }
  base_res <- do.call(rbind, base_res)
  print(base_res)
  write.csv(base_res, "results/randomforest/1_baseline_valid.csv", row.names = FALSE)
  cat("모두 정상으로 예측 시 검증 Accuracy:", round(1 - mean(get_split("basic","valid")$y01), 4), "\n")
}
