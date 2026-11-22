if (!requireNamespace("nnet", quietly = TRUE)) {
  install.packages("nnet")
}

# use basic data
set.seed(99)

nn_regularized <- nnet::nnet(
  x = as.matrix(x_train),
  y = matrix(y_train, ncol = 1),
  size = 3,
  entropy = TRUE,
  linout = FALSE,
  decay = 0.1,
  rang = 0.1,
  maxit = 500,
  MaxNWts = 10000,
  trace = FALSE
)

# 0 = optimisation has converged
nn_regularized$convergence


train_score_reg <- as.numeric(
  predict(
    nn_regularized,
    newdata = as.matrix(x_train),
    type = "raw"
  )
)

valid_score_reg <- as.numeric(
  predict(
    nn_regularized,
    newdata = as.matrix(x_valid),
    type = "raw"
  )
)

train_cm_reg <- evaluate_nn(y_train, train_score_reg)
valid_cm_reg <- evaluate_nn(y_valid, valid_score_reg)

comparison <- rbind(
  Original_Train = get_metrics(train_cm),
  Original_Validation = get_metrics(valid_cm),
  Regularized_Train = get_metrics(train_cm_reg),
  Regularized_Validation = get_metrics(valid_cm_reg)
)

round(comparison, 4)

valid_cm_reg$table

# actual normal/scam score distribution
tapply(valid_score_reg, y_valid, summary)

# check if focused on int
head(
  sort(table(round(valid_score_reg, 6)), decreasing = TRUE),
  10
)


thresholds_reg <- c(
  0.01, 0.02, 0.03, 0.04, 0.05,
  0.075, 0.10, 0.15, 0.20, 0.30, 0.50
)

threshold_results_reg <- do.call(
  rbind,
  lapply(thresholds_reg, function(th) {

    cm <- evaluate_nn(
      y_valid,
      valid_score_reg,
      threshold = th
    )

    data.frame(
      Threshold = th,
      t(get_metrics(cm)),
      Flagged = sum(valid_score_reg >= th),
      TP = unname(cm$table["1", "1"]),
      FP = unname(cm$table["1", "0"]),
      FN = unname(cm$table["0", "1"]),
      row.names = NULL
    )
  })
)

print(threshold_results_reg, digits = 4, row.names = FALSE)

# row with highest F1
best_reg <- threshold_results_reg[
  which.max(threshold_results_reg$F1),
  ,
  drop = FALSE
]

best_reg