# fix model settings (1995 검증 결과로 결정, 1996 테스트를 본 뒤에는 바꾸지 않는다)
# basic: k = 101, original training data (no oversampling)
# extended: k = 31, original training data (no oversampling)
# 오버샘플링은 검증에서 뚜렷한 개선이 없어 최종 모델에 쓰지 않는다. (3-oversampling.r, 4-extended.r)
final_k_basic <- 101
final_k_ext <- 31

stopifnot(
  final_k_basic == best_k_basic,
  final_k_ext == best_k_ext
)

# ---------------------------------------------------------------
# 1. choose threshold on 1995 validation (F1이 가장 높은 기준, 팀원들과 같은 방식)
# ---------------------------------------------------------------
valid_score_basic <- basic_tuning$scores[[as.character(final_k_basic)]]
valid_score_ext <- ext_tuning$scores[[as.character(final_k_ext)]]

# kNN 점수는 0, 1/k, 2/k ... 값만 가지므로 실제로 나온 점수 값들을 후보 기준으로 쓴다
f1_by_threshold <- function(actual, score) {
  thresholds <- sort(unique(score[score > 0]))

  do.call(rbind, lapply(thresholds, function(th) {
    cm <- evaluate_knn(actual, score, threshold = th)
    data.frame(
      Threshold = th,
      t(get_metrics(cm)),
      Flagged = sum(score >= th),
      TP = unname(cm$table["1", "1"]),
      FP = unname(cm$table["1", "0"]),
      FN = unname(cm$table["0", "1"]),
      row.names = NULL
    )
  }))
}

threshold_basic <- f1_by_threshold(y_valid, valid_score_basic)
threshold_ext <- f1_by_threshold(y_valid, valid_score_ext)

final_basic_threshold <- threshold_basic$Threshold[which.max(threshold_basic$F1)]
final_ext_threshold <- threshold_ext$Threshold[which.max(threshold_ext$F1)]

print(threshold_basic[which.max(threshold_basic$F1), ], digits = 4, row.names = FALSE)
print(threshold_ext[which.max(threshold_ext$F1), ], digits = 4, row.names = FALSE)

# ---------------------------------------------------------------
# 2. 1996 test data
# ---------------------------------------------------------------
x_test_basic <- as.data.frame(p$basic$test$x_nn)
x_test_ext <- as.data.frame(p$extended$test$x_nn)

names(x_test_basic) <- make.names(names(x_test_basic), unique = TRUE)
names(x_test_ext) <- make.names(names(x_test_ext), unique = TRUE)

y_test <- p$basic$test$y_numeric

stopifnot(
  identical(names(x_train), names(x_test_basic)),
  identical(names(x_train_ext), names(x_test_ext)),
  identical(y_test, p$extended$test$y_numeric),
  identical(p$basic$test$id, p$extended$test$id)
)

# prediction: 학습 데이터는 1994년만 사용 (1995 검증 데이터는 이웃으로 넣지 않음)
# 검증(2-tunek.r)과 똑같은 절차로 점수를 만든다:
# 가장 큰 k(201)로 이웃을 찾은 뒤 앞에서부터 최종 k개만 사용
test_nbrs_basic <- knn_neighbors(x_train, x_test_basic, y_train, max(k_grid))
test_nbrs_ext <- knn_neighbors(x_train_ext, x_test_ext, y_train, max(k_grid))

test_score_basic <- score_from_neighbors(test_nbrs_basic, y_train, final_k_basic)
test_score_ext <- score_from_neighbors(test_nbrs_ext, y_train, final_k_ext)

# eval with fixed thresholds
test_cm_basic <- evaluate_knn(y_test, test_score_basic, threshold = final_basic_threshold)
test_cm_ext <- evaluate_knn(y_test, test_score_ext, threshold = final_ext_threshold)

test_cm_basic$table
test_cm_ext$table

valid_cm_basic <- evaluate_knn(y_valid, valid_score_basic, threshold = final_basic_threshold)
valid_cm_ext <- evaluate_knn(y_valid, valid_score_ext, threshold = final_ext_threshold)

final_results <- rbind(
  Basic_Validation = get_metrics(valid_cm_basic),
  Basic_Test = get_metrics(test_cm_basic),
  Extended_Validation = get_metrics(valid_cm_ext),
  Extended_Test = get_metrics(test_cm_ext)
)

round(final_results, 4)

# confusion counts (조사 대상 = 점수가 분류 기준 이상인 청구)
count_table <- function(cm) {
  c(
    Flagged = unname(cm$table["1", "0"] + cm$table["1", "1"]),
    TP = unname(cm$table["1", "1"]),
    FP = unname(cm$table["1", "0"]),
    FN = unname(cm$table["0", "1"]),
    TN = unname(cm$table["0", "0"])
  )
}

final_counts <- rbind(
  Basic_Validation = count_table(valid_cm_basic),
  Basic_Test = count_table(test_cm_basic),
  Extended_Validation = count_table(valid_cm_ext),
  Extended_Test = count_table(test_cm_ext)
)

final_counts

# Lift (top 5·10·20%) and AUC
final_lift <- rbind(
  Basic_Validation = lift_table(y_valid, valid_score_basic),
  Basic_Test = lift_table(y_test, test_score_basic),
  Extended_Validation = lift_table(y_valid, valid_score_ext),
  Extended_Test = lift_table(y_test, test_score_ext)
)

round(final_lift, 3)

# accuracy when predicting all normal
mean(y_test == 0)

# 참고 계산 (의사결정나무 문서와 같은 방식): 회피 손실 = 조사비의 13배, 조사비 1건 단위
c(
  Basic = 13 * final_counts["Basic_Test", "TP"] - final_counts["Basic_Test", "Flagged"],
  Extended = 13 * final_counts["Extended_Test", "TP"] - final_counts["Extended_Test", "Flagged"]
)

# ---------------------------------------------------------------
# 3. ROC curve & gain chart (1996 test)
# ---------------------------------------------------------------
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)

roc_basic <- pROC::roc(y_test, test_score_basic, quiet = TRUE)
roc_ext <- pROC::roc(y_test, test_score_ext, quiet = TRUE)

png(file = "results/figures/knn_roc_test.png", width = 600, height = 600)
plot(roc_basic, col = "gray40", main = "kNN ROC (1996 test)")
plot(roc_ext, col = "blue", add = TRUE)
legend("bottomright",
       c(paste("Basic, AUC =", round(pROC::auc(roc_basic), 3)),
         paste("Extended, AUC =", round(pROC::auc(roc_ext), 3))),
       col = c("gray40", "blue"), lty = 1)
dev.off()

# cumulative gains chart: 점수가 높은 청구부터 조사할 때 누적 적발 건수 (수업 T2 lift chart)
# 같은 점수(동점) 청구들은 그 묶음의 평균 적발률만큼씩 쌓는다.
# = 동점 안에서 무작위로 고른다고 볼 때의 기대값으로, Lift 표(lift_at)와 같은 동점 처리 방식이다.
cumulative_tp <- function(actual, score) {
  ord <- order(score, decreasing = TRUE)
  sorted_actual <- actual[ord]
  sorted_score <- score[ord]
  cumsum(ave(sorted_actual, sorted_score))
}

# check: 그래프의 상위 10% 지점이 Lift 표와 같은 값인지 확인
n_top10 <- round(length(y_test) * 0.10)
stopifnot(
  all.equal(cumulative_tp(y_test, test_score_ext)[n_top10] / n_top10 / mean(y_test),
            unname(lift_at(y_test, test_score_ext, 0.10))),
  all.equal(cumulative_tp(y_test, test_score_basic)[n_top10] / n_top10 / mean(y_test),
            unname(lift_at(y_test, test_score_basic, 0.10)))
)

png(file = "results/figures/knn_gain_test.png", width = 600, height = 600)
plot(c(0, cumulative_tp(y_test, test_score_ext)) ~ c(0, seq_along(y_test)),
     xlab = "# cases", ylab = "Cumulative", main = "kNN Cumulative Gains Chart (1996 test)",
     type = "l", col = "blue")
lines(c(0, cumulative_tp(y_test, test_score_basic)) ~ c(0, seq_along(y_test)),
      col = "gray40")
lines(c(0, sum(y_test)) ~ c(0, length(y_test)), lty = 2)
legend("bottomright", c("Extended", "Basic", "Random"),
       col = c("blue", "gray40", "black"), lty = c(1, 1, 2))
dev.off()

# ---------------------------------------------------------------
# 4. save scores (의사결정나무 팀원과 같은 형식: claim_id, actual, score)
# ---------------------------------------------------------------
dir.create("results/validation", recursive = TRUE, showWarnings = FALSE)
dir.create("results/test", recursive = TRUE, showWarnings = FALSE)

write.csv(data.frame(claim_id = p$basic$valid$id, actual = y_valid, score = valid_score_basic),
          "results/validation/knn_basic.csv", row.names = FALSE)
write.csv(data.frame(claim_id = p$extended$valid$id, actual = y_valid, score = valid_score_ext),
          "results/validation/knn_extended.csv", row.names = FALSE)
write.csv(data.frame(claim_id = p$basic$test$id, actual = y_test, score = test_score_basic),
          "results/test/knn_basic.csv", row.names = FALSE)
write.csv(data.frame(claim_id = p$extended$test$id, actual = y_test, score = test_score_ext),
          "results/test/knn_extended.csv", row.names = FALSE)
