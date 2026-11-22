set.seed(99)

normal_idx <- which(y_train == 0)
fraud_idx <- which(y_train == 1)

oversampled_idx <- c(
  normal_idx,
  sample(
    fraud_idx,
    size = length(normal_idx),
    replace = TRUE
  )
)

oversampled_idx <- sample(oversampled_idx)

x_train_os <- as.matrix(x_train)[oversampled_idx, , drop = FALSE]
y_train_os <- y_train[oversampled_idx]

table(y_train_os)

# keep thresholds & structure the same
set.seed(99)

nn_os <- nnet::nnet(
  x = x_train_os,
  y = matrix(y_train_os, ncol = 1),
  size = 1,
  entropy = TRUE,
  linout = FALSE,
  decay = 1,
  rang = 0.1,
  maxit = 1000,
  MaxNWts = 10000,
  trace = FALSE
)

nn_os$convergence

valid_score_os <- as.numeric(
  predict(nn_os, as.matrix(x_valid), type = "raw")
)

os_thresholds <- seq(0.01, 0.99, by = 0.01)

os_results <- do.call(
  rbind,
  lapply(os_thresholds, function(th) {

    cm <- evaluate_nn(y_valid, valid_score_os, threshold = th)

    data.frame(
      Threshold = th,
      t(get_metrics(cm)),
      Flagged = sum(valid_score_os >= th),
      TP = unname(cm$table["1", "1"]),
      FP = unname(cm$table["1", "0"]),
      FN = unname(cm$table["0", "1"]),
      row.names = NULL
    )
  })
)

best_os <- os_results[
  which.max(os_results$F1),
  ,
  drop = FALSE
]

best_os

subset(os_results, abs(Threshold - 0.5) < 1e-8)

## 이 설정/seed 에서는 오버샘플링의 이점 확인 불가