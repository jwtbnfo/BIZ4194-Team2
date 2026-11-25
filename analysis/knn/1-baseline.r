# load packages (수업 kNN 실습과 같은 패키지)
if (!requireNamespace("FNN", quietly = TRUE)) {
  install.packages("FNN")
}
library(FNN)

if (!requireNamespace("caret", quietly = TRUE)) {
  install.packages("caret")
}
library(caret)

if (!requireNamespace("pROC", quietly = TRUE)) {
  install.packages("pROC")
}
library(pROC)

# call source file
p <- readRDS("src/processed/preprocessed_claims.rds")

# create train/valid data
# x_nn: 범주형은 원-핫(0/1), Age와 Deductible은 1994 학습 데이터 기준으로 표준화된 행렬
# kNN은 거리를 쓰므로 수업처럼 정규화된 입력이 필요하고, 공통 전처리가 이미 학습 데이터 기준으로 해두었다
x_train <- as.data.frame(p$basic$train$x_nn)
x_valid <- as.data.frame(p$basic$valid$x_nn)

y_train <- p$basic$train$y_numeric
y_valid <- p$basic$valid$y_numeric

names(x_train) <- make.names(names(x_train), unique = TRUE)
names(x_valid) <- make.names(names(x_valid), unique = TRUE)

# check
print(dim(x_train))
print(dim(x_valid))
stopifnot(identical(names(x_train), names(x_valid)))

# ---------------------------------------------------------------
# helper functions (모든 단계에서 같이 쓰는 함수)
# ---------------------------------------------------------------

# 사기 점수 = k개 최근접 이웃 중 사기(1)의 비율
# FNN::knn이 돌려주는 nn.index(이웃 번호, 가까운 순서)로 이웃의 실제 정답을 찾아 평균을 낸다.
# 여러 k를 비교할 때 매번 거리를 다시 계산하면 오래 걸리므로,
# 가장 큰 k로 한 번만 이웃을 찾은 뒤 앞에서부터 k개 열만 잘라 쓴다.
knn_neighbors <- function(train_x, test_x, train_y, k) {
  nn <- FNN::knn(
    train = train_x,
    test = test_x,
    cl = factor(train_y, levels = c(0, 1)),
    k = k
  )
  attr(nn, "nn.index")
}

score_from_neighbors <- function(nbrs, train_y, k) {
  nbrs_k <- nbrs[, 1:k, drop = FALSE]
  rowMeans(matrix(train_y[nbrs_k], nrow = nrow(nbrs_k)))
}

knn_score <- function(train_x, test_x, train_y, k) {
  nbrs <- knn_neighbors(train_x, test_x, train_y, k)
  score_from_neighbors(nbrs, train_y, k)
}

# classify and eval normal/scam by threshold (신경망 팀원 코드와 같은 형식)
evaluate_knn <- function(actual, score, threshold = 0.5) {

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

# Lift at top pct (수업 T2의 cumulative lift)
# = 점수 상위 pct 청구 안의 사기 비율 / 전체 사기 비율
# kNN 점수는 (0, 1/k, 2/k, ...)처럼 값이 띄엄띄엄이라 경계에 동점이 많다.
# 경계 동점 청구는 무작위로 골랐을 때의 기대값으로 계산해 순서에 따라 결과가 바뀌지 않게 했다.
lift_at <- function(actual, score, pct) {
  n_pick <- round(length(score) * pct)
  boundary <- sort(score, decreasing = TRUE)[n_pick]
  above <- score > boundary
  at <- score == boundary
  expected_tp <- sum(actual[above]) +
    (n_pick - sum(above)) * mean(actual[at])
  (expected_tp / n_pick) / mean(actual)
}

lift_table <- function(actual, score) {
  c(
    Lift_5 = lift_at(actual, score, 0.05),
    Lift_10 = lift_at(actual, score, 0.10),
    Lift_20 = lift_at(actual, score, 0.20),
    AUC = as.numeric(pROC::auc(pROC::roc(actual, score, quiet = TRUE)))
  )
}

# ---------------------------------------------------------------
# baseline: 수업 실습처럼 k = 3, 다수결(0.5) 분류
# ---------------------------------------------------------------
set.seed(99)

knn_basic_k3 <- FNN::knn(
  train = x_train,
  test = x_valid,
  cl = factor(y_train, levels = c(0, 1)),
  k = 3
)

baseline_cm <- caret::confusionMatrix(
  knn_basic_k3,
  factor(y_valid, levels = c(0, 1)),
  positive = "1"
)

baseline_cm$table
round(get_metrics(baseline_cm), 4)

# accuracy table for k = 1 ~ 14 (수업 실습의 accuracy.df와 같은 방식)
accuracy.df <- data.frame(k = seq(1, 14, 1), accuracy = rep(0, 14), recall = rep(0, 14))

for (i in 1:14) {
  knn.pred <- FNN::knn(
    train = x_train,
    test = x_valid,
    cl = factor(y_train, levels = c(0, 1)),
    k = i
  )
  cm <- caret::confusionMatrix(
    knn.pred,
    factor(y_valid, levels = c(0, 1)),
    positive = "1"
  )
  accuracy.df[i, "accuracy"] <- cm$overall["Accuracy"]
  accuracy.df[i, "recall"] <- cm$byClass["Sensitivity"]
}

print(accuracy.df, digits = 4)

# accuracy when predicting all normal
mean(y_valid == 0)

## k가 커질수록 Accuracy는 '모두 정상'(94.2%)에 다가가지만 Recall은 0에 가까워진다.
## 사기가 6.66%뿐이라 이웃 과반이 사기인 경우가 거의 없기 때문이다.
## 따라서 Accuracy로 k를 고르지 않고, 사기 점수(이웃 중 사기 비율)의 순위를 Lift로 평가한다.
