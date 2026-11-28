# =====================================================================
# tree_fraud.r  -  Decision Tree (rpart) : 자동차보험 청구 사기 탐지
# BIZ 4194 Team 2 / 담당: Decision Tree
#
# 실행 방법
#   1) RStudio에서 이 파일을 열고, 작업 폴더(Working Directory)를
#      저장소 최상위 폴더로 맞춘다.  (Session > Set Working Directory)
#   2) Session > Restart R 을 누른 뒤, Source(Ctrl+Shift+S)로 전체 실행.
#
# 필요한 입력 : src/processed/preprocessed_claims.rds
# 만드는 파일 : results/validation/tree_basic.csv, tree_extended.csv
#               results/test/tree_basic.csv,       tree_extended.csv
#
# 원칙 : 설정(cp, minbucket, maxdepth)과 분류 기준(threshold)은
#        1995 검증 데이터로만 정한다. 1996 테스트는 맨 마지막에 한 번만
#        평가하며, 그 결과를 본 뒤 설정을 바꾸지 않는다.
# =====================================================================

library(rpart)
library(rpart.plot)   # 트리 그림용 (아래 6단계에서만 사용)

set.seed(99)

p <- readRDS("src/processed/preprocessed_claims.rds")

# ---------------------------------------------------------------------
# 0. 함수 정의
# ---------------------------------------------------------------------

# 점수 상위 frac(예: 0.10) 비율 청구의 적발률 / 전체 적발률
lift_at <- function(actual, score, frac) {
  n   <- round(length(score) * frac)
  idx <- order(-score)[seq_len(n)]
  mean(actual[idx]) / mean(actual)
}

# 1994 학습 데이터로 rpart 트리 만들기
fit_final <- function(fs, cp, minbucket, maxdepth) {
  tr <- cbind(p[[fs]]$train$x_factor, FraudFound_P = p[[fs]]$train$y)
  rpart(FraudFound_P ~ ., data = tr, method = "class",
        control = rpart.control(cp = cp, minbucket = minbucket,
                                maxdepth = maxdepth, xval = 0))
}

# 팀 공통 결과 형식: claim_id, actual, score(= class 1 예측 확률)
make_result <- function(m, fs, split = "valid") {
  d <- p[[fs]][[split]]
  data.frame(claim_id = d$id,
             actual   = d$y_numeric,
             score    = as.numeric(predict(m, newdata = d$x_factor,
                                           type = "prob")[, "1"]))
}

# 분류 기준(th) 이상이면 1로 분류했을 때의 지표
cls_metrics <- function(actual, score, th) {
  pred <- as.integer(score >= th)
  TP <- sum(pred == 1 & actual == 1); FP <- sum(pred == 1 & actual == 0)
  FN <- sum(pred == 0 & actual == 1); TN <- sum(pred == 0 & actual == 0)
  rec <- TP / (TP + FN); spe <- TN / (TN + FP); pre <- TP / (TP + FP)
  c(Threshold = th,
    Accuracy = (TP + TN) / length(actual),
    Recall = rec, Specificity = spe, Precision = pre,
    F1 = 2 * pre * rec / (pre + rec),
    Balanced_Accuracy = (rec + spe) / 2,
    Flagged = TP + FP, TP = TP, FP = FP, FN = FN, TN = TN)
}

# 검증 데이터에서 F1이 가장 높은 분류 기준 찾기
best_th <- function(actual, score) {
  ths <- sort(unique(score))
  f1s <- sapply(ths, function(t) cls_metrics(actual, score, t)["F1"])
  ths[which.max(f1s)]
}

# ---------------------------------------------------------------------
# 1. 설정 튜닝 (1994 학습 -> 1995 검증 Lift로 비교)  60개 조합
# ---------------------------------------------------------------------
grid <- expand.grid(cp        = c(0.0005, 0.001, 0.002, 0.004),
                    minbucket = c(10, 20, 50),
                    maxdepth  = c(3, 4, 5, 6, 8))

tune_tree <- function(fs) {
  out <- lapply(seq_len(nrow(grid)), function(i) {
    g <- grid[i, ]
    m <- fit_final(fs, g$cp, g$minbucket, g$maxdepth)
    r <- make_result(m, fs, "valid")
    data.frame(cp = g$cp, minbucket = g$minbucket, maxdepth = g$maxdepth,
               leaves = sum(m$frame$var == "<leaf>"),
               lift5  = lift_at(r$actual, r$score, 0.05),
               lift10 = lift_at(r$actual, r$score, 0.10),
               lift20 = lift_at(r$actual, r$score, 0.20))
  })
  do.call(rbind, out)
}

res_b <- tune_tree("basic")
res_e <- tune_tree("extended")
cat("\n[Basic 튜닝: 상위 10% Lift 기준 상위 10개]\n")
print(head(res_b[order(-res_b$lift10), ], 10))
cat("\n[Extended 튜닝: 상위 10% Lift 기준 상위 10개]\n")
print(head(res_e[order(-res_e$lift10), ], 10))

# ---------------------------------------------------------------------
# 2. 오버샘플링 비교 (학습 데이터에만 적용, 비교용 - 최종 모델에는 미사용)
# ---------------------------------------------------------------------
os_fit <- function(fs, cp, minbucket, maxdepth, seed = 1) {
  set.seed(seed)
  tr  <- cbind(p[[fs]]$train$x_factor, FraudFound_P = p[[fs]]$train$y)
  pos <- which(tr$FraudFound_P == "1")
  neg <- which(tr$FraudFound_P == "0")
  idx <- c(neg, sample(pos, length(neg), replace = TRUE))
  rpart(FraudFound_P ~ ., data = tr[idx, ], method = "class",
        control = rpart.control(cp = cp, minbucket = minbucket,
                                maxdepth = maxdepth, xval = 0))
}

os_check <- function(fs, cp, maxdepth) {
  one <- function(m, label, mb) {
    r <- make_result(m, fs, "valid")
    data.frame(model = fs, method = label, minbucket = mb,
               leaves = sum(m$frame$var == "<leaf>"),
               lift5  = lift_at(r$actual, r$score, 0.05),
               lift10 = lift_at(r$actual, r$score, 0.10),
               lift20 = lift_at(r$actual, r$score, 0.20))
  }
  base <- one(fit_final(fs, cp, 10, maxdepth), "no_oversampling", 10)
  os   <- lapply(c(10, 30, 60), function(mb)
            one(os_fit(fs, cp, mb, maxdepth), "oversampling", mb))
  do.call(rbind, c(list(base), os))
}

cat("\n[오버샘플링 비교]\n")
print(os_check("basic",    0.0005, 8))
print(os_check("extended", 0.001,  8))

# ---------------------------------------------------------------------
# 3. 최종 모델 (검증 Lift 기준으로 확정한 설정)
# ---------------------------------------------------------------------
tree_basic <- fit_final("basic",    cp = 0.0005, minbucket = 10, maxdepth = 8)
tree_ext   <- fit_final("extended", cp = 0.001,  minbucket = 10, maxdepth = 8)

# ---------------------------------------------------------------------
# 4. 검증(1995) 결과 저장 + 분류 기준(F1 최대) 결정
# ---------------------------------------------------------------------
dir.create("results/validation", recursive = TRUE, showWarnings = FALSE)
dir.create("results/test",       recursive = TRUE, showWarnings = FALSE)

vb <- make_result(tree_basic, "basic",    "valid")
ve <- make_result(tree_ext,   "extended", "valid")
write.csv(vb, "results/validation/tree_basic.csv",    row.names = FALSE)
write.csv(ve, "results/validation/tree_extended.csv", row.names = FALSE)

th_b <- best_th(vb$actual, vb$score)
th_e <- best_th(ve$actual, ve$score)
cat("\n분류 기준(검증 F1 최대): Basic =", th_b, " Extended =", th_e, "\n")

# ---------------------------------------------------------------------
# 5. 테스트(1996) 평가  -  마지막에 한 번만. 이후 설정 변경 금지.
# ---------------------------------------------------------------------
tb <- make_result(tree_basic, "basic",    "test")
te_ <- make_result(tree_ext,  "extended", "test")
write.csv(tb,  "results/test/tree_basic.csv",    row.names = FALSE)
write.csv(te_, "results/test/tree_extended.csv", row.names = FALSE)

final_tab <- rbind(
  Basic_Validation    = cls_metrics(vb$actual,  vb$score,  th_b),
  Basic_Test          = cls_metrics(tb$actual,  tb$score,  th_b),
  Extended_Validation = cls_metrics(ve$actual,  ve$score,  th_e),
  Extended_Test       = cls_metrics(te_$actual, te_$score, th_e))
cat("\n[최종 성능: 분류 기준 적용]\n")
print(final_tab)

fracs <- c(0.05, 0.10, 0.20)
lift_tab <- rbind(
  Basic_Validation    = sapply(fracs, function(f) lift_at(vb$actual,  vb$score,  f)),
  Basic_Test          = sapply(fracs, function(f) lift_at(tb$actual,  tb$score,  f)),
  Extended_Validation = sapply(fracs, function(f) lift_at(ve$actual,  ve$score,  f)),
  Extended_Test       = sapply(fracs, function(f) lift_at(te_$actual, te_$score, f)))
colnames(lift_tab) <- c("상위5%", "상위10%", "상위20%")
cat("\n[Lift]\n")
print(round(lift_tab, 3))

# ---------------------------------------------------------------------
# 6. 변수 중요도, 트리 그림, 레드플래그 규칙 확인
# ---------------------------------------------------------------------
cat("\n[변수 중요도 상위 10: Basic]\n")
print(round(head(tree_basic$variable.importance, 10), 1))
cat("\n[변수 중요도 상위 10: Extended]\n")
print(round(head(tree_ext$variable.importance, 10), 1))

# 읽기 쉬운 작은 트리(설명용)
tree_ext_small <- fit_final("extended", cp = 0.001, minbucket = 10, maxdepth = 4)
rpart.plot(tree_ext_small, type = 4, extra = 104, under = TRUE,
           faclen = 0, cex = 0.7, roundint = FALSE)

# 규칙에 쓰는 보장 유형
types_A <- c("Sedan - All Perils", "Sport - Collision",
             "Utility - All Perils", "Utility - Collision")
types_L <- c("Sedan - Liability", "Sport - All Perils",
             "Sport - Liability", "Utility - Liability")

rules <- list(
  "R1 가입자과실+4개보장" = function(d)
    d$Fault == "Policy Holder" & d$PolicyType %in% types_A,
  "R2 R1+젊은나이+월화금" = function(d)
    d$Fault == "Policy Holder" & d$PolicyType %in% types_A &
    d$AgeOfPolicyHolder %in% c("16 to 17", "21 to 25") &
    d$DayOfWeekClaimed %in% c("Friday", "Monday", "Tuesday"),
  "R3 제3자과실+주소변경2~3년" = function(d)
    d$Fault == "Third Party" & d$AddressChange_Claim == "2 to 3 years",
  "R4 가입자과실+Sedan-Coll" = function(d)
    d$Fault == "Policy Holder" & d$PolicyType == "Sedan - Collision",
  "R5 Liability계열" = function(d)
    d$PolicyType %in% types_L)

# 규칙은 Fault 변수가 있는 extended 데이터로 확인한다
get_df <- function(split) {
  cbind(p$extended[[split]]$x_factor, fraud_flag = p$extended[[split]]$y_numeric)
}

check <- function(d) {
  t(sapply(rules, function(f) {
    idx <- f(d)
    c(건수 = sum(idx), 적발 = sum(d$fraud_flag[idx]),
      적발률 = round(mean(d$fraud_flag[idx]), 3))
  }))
}

tr <- get_df("train"); va <- get_df("valid"); te <- get_df("test")
cat("\n[규칙 확인 1994]\n"); print(check(tr))
cat("\n[규칙 확인 1995]\n"); print(check(va))
cat("\n[규칙 확인 1996]\n"); print(check(te))

cat("\n완료: results/validation, results/test 에 CSV 4개가 저장되었습니다.\n")
