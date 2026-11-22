# call extended data
x_train_ext <- as.data.frame(p$extended$train$x_nn)
x_valid_ext <- as.data.frame(p$extended$valid$x_nn)

names(x_train_ext) <- make.names(names(x_train_ext), unique = TRUE)
names(x_valid_ext) <- make.names(names(x_valid_ext), unique = TRUE)

stopifnot(
  identical(names(x_train_ext), names(x_valid_ext)),
  identical(y_train, p$extended$train$y_numeric),
  identical(y_valid, p$extended$valid$y_numeric),
  identical(p$basic$train$id, p$extended$train$id),
  identical(p$basic$valid$id, p$extended$valid$id)
)

dim(x_train_ext)
dim(x_valid_ext)

common_thresholds <- seq(0.01, 0.99, by = 0.01)

evaluate_thresholds <- function(score) {
  do.call(rbind, lapply(common_thresholds, function(th) {
    cm <- evaluate_nn(y_valid, score, threshold = th)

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

# call run 10 (baseline model)
basic_threshold_results <- evaluate_thresholds(
  runs[[10]]$valid_score
)

best_basic_common <- basic_threshold_results[
  which.max(basic_threshold_results$F1),
  ,
  drop = FALSE
]

# train extended model
ext_runs <- list()
ext_results <- list()

for (s in c(99, 123, 2026)) {

  set.seed(s)

  model_ext <- nnet::nnet(
    x = as.matrix(x_train_ext),
    y = matrix(y_train, ncol = 1),
    size = 1,
    entropy = TRUE,
    linout = FALSE,
    decay = 1,
    rang = 0.1,
    maxit = 1000,
    MaxNWts = 10000,
    trace = FALSE
  )

  score_ext <- as.numeric(
    predict(model_ext, as.matrix(x_valid_ext), type = "raw")
  )

  threshold_table <- evaluate_thresholds(score_ext)

  best_row <- threshold_table[
    which.max(threshold_table$F1),
    ,
    drop = FALSE
  ]

  key <- as.character(s)

  ext_runs[[key]] <- list(
    model = model_ext,
    valid_score = score_ext,
    thresholds = threshold_table
  )

  ext_results[[key]] <- data.frame(
    Seed = s,
    Convergence = model_ext$convergence,
    best_row,
    row.names = NULL
  )
}

ext_results <- do.call(rbind, ext_results)

print(best_basic_common, digits = 4)
print(ext_results, digits = 4, row.names = FALSE)