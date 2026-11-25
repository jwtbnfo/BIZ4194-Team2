for (pkg in c("adabag", "rpart", "caret", "pROC")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}
library(adabag)
library(rpart)
library(caret)
library(pROC)

p <- readRDS("src/processed/preprocessed_claims.rds")

# 트리 모델이라 원-핫/표준화 없이 factor 데이터(x_factor) 사용
make_df <- function(part) {
  d <- part$x_factor
  d$FraudFound_P <- part$y
  d
}

train.df <- make_df(p$basic$train)
valid.df <- make_df(p$basic$valid)

y_train <- p$basic$train$y_numeric
y_valid <- p$basic$valid$y_numeric

dim(train.df)
dim(valid.df)
stopifnot(identical(names(train.df), names(valid.df)))
table(train.df$FraudFound_P)

# helper functions
log_step <- function(...) {
  message(format(Sys.time(), "%H:%M:%S"), " ", ...)
}

boost_score <- function(model, newdata, n_trees = length(model$trees)) {
  predict(model, newdata = newdata, newmfinal = n_trees)$prob[, 2]
}

evaluate_boost <- function(actual, score, threshold = 0.5) {
  predicted <- factor(
    ifelse(score >= threshold, "1", "0"),
    levels = c("0", "1")
  )

  caret::confusionMatrix(
    data = predicted,
    reference = factor(actual, levels = c("0", "1")),
    positive = "1",
    mode = "everything"
  )
}

get_metrics <- function(cm) {
  c(
    Accuracy = unname(cm$overall["Accuracy"]),
    Recall = unname(cm$byClass["Sensitivity"]),
    Specificity = unname(cm$byClass["Specificity"]),
    Precision = unname(cm$byClass["Pos Pred Value"]),
    F1 = unname(cm$byClass["F1"]),
    Balanced_Accuracy = unname(cm$byClass["Balanced Accuracy"])
  )
}

# 경계 동점은 기대값으로 처리 (kNN 코드와 동일)
expected_tp_at <- function(actual, score, pct) {
  n_pick <- round(length(score) * pct)
  boundary <- sort(score, decreasing = TRUE)[n_pick]
  above <- score > boundary
  at <- score == boundary
  sum(actual[above]) + (n_pick - sum(above)) * mean(actual[at])
}

lift_at <- function(actual, score, pct) {
  n_pick <- round(length(score) * pct)
  (expected_tp_at(actual, score, pct) / n_pick) / mean(actual)
}

lift_table <- function(actual, score) {
  c(
    Lift_5 = lift_at(actual, score, 0.05),
    Lift_10 = lift_at(actual, score, 0.10),
    Lift_20 = lift_at(actual, score, 0.20),
    AUC = as.numeric(pROC::auc(pROC::roc(actual, score, quiet = TRUE)))
  )
}

topk_table <- function(actual, score, pcts = c(0.05, 0.10, 0.20)) {
  do.call(rbind, lapply(pcts, function(pct) {
    n_pick <- round(length(score) * pct)
    tp <- expected_tp_at(actual, score, pct)
    data.frame(
      Top = paste0(pct * 100, "%"),
      Investigated = n_pick,
      Detected = tp,
      Lift = (tp / n_pick) / mean(actual),
      Precision = tp / n_pick,
      Sensitivity = tp / sum(actual),
      row.names = NULL
    )
  }))
}

# baseline: 수업 실습 기본 설정
set.seed(99)
boost <- boosting(FraudFound_P ~ ., data = train.df)

bt.pred <- predict(boost, valid.df)
head(bt.pred$class, n = 20)

baseline_cm <- caret::confusionMatrix(
  factor(bt.pred$class, levels = c("0", "1")),
  valid.df$FraudFound_P,
  positive = "1"
)

baseline_cm$table
round(get_metrics(baseline_cm), 4)

# accuracy when predicting all normal
mean(y_valid == 0)

# 0.5 기준 분류는 Recall이 매우 낮음 -> 사기 점수 순위(Lift)로 평가
baseline_score <- bt.pred$prob[, 2]
round(lift_table(y_valid, baseline_score), 3)
