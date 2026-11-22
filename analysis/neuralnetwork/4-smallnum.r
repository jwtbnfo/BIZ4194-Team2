# 6 settings * 3 seeds = 18 times of ML
configs <- expand.grid(
  size = c(1, 3, 5),
  decay = c(0.1, 1)
)

seeds <- c(99, 123, 2026)

threshold_grid <- seq(0.01, 0.50, by = 0.01)

runs <- list()
results <- list()
k <- 0

for (i in seq_len(nrow(configs))) {
  for (s in seeds) {

    k <- k + 1
    set.seed(s)

    model <- nnet::nnet(
      x = as.matrix(x_train),
      y = matrix(y_train, ncol = 1),
      size = configs$size[i],
      entropy = TRUE,
      linout = FALSE,
      decay = configs$decay[i],
      rang = 0.1,
      maxit = 1000,
      MaxNWts = 10000,
      trace = FALSE
    )

    score <- as.numeric(
      predict(model, as.matrix(x_valid), type = "raw")
    )

    # F1 for each category
    f1_values <- vapply(threshold_grid, function(th) {
      pred <- score >= th

      tp <- sum(pred & y_valid == 1)
      fp <- sum(pred & y_valid == 0)
      fn <- sum(!pred & y_valid == 1)

      2 * tp / (2 * tp + fp + fn)
    }, numeric(1))

    best_threshold <- threshold_grid[which.max(f1_values)]

    cm <- evaluate_nn(
      y_valid, score,
      threshold = best_threshold
    )

    results[[k]] <- data.frame(
      Run = k,
      Size = configs$size[i],
      Decay = configs$decay[i],
      Seed = s,
      Convergence = model$convergence,
      Threshold = best_threshold,
      t(get_metrics(cm)),
      Flagged = sum(score >= best_threshold),
      row.names = NULL
    )

    runs[[k]] <- list(
      model = model,
      valid_score = score
    )

    cat("Completed:", k, "/ 18\n")
  }
}

tuning_results <- do.call(rbind, results)

# show converged model first
tuning_results <- tuning_results[
  order(tuning_results$Convergence, -tuning_results$F1),
]

print(tuning_results, digits = 4, row.names = FALSE)

# each setting's 3 seeds' mean and S.D
converged_results <- subset(tuning_results, Convergence == 0)

if (nrow(converged_results) > 0) {
  config_summary <- aggregate(
    F1 ~ Size + Decay,
    data = converged_results,
    FUN = function(x) c(
      Mean = mean(x),
      SD = if (length(x) > 1) sd(x) else NA_real_,
      N = length(x)
    )
  )

  print(config_summary, digits = 4)
}


# preserve run 10
baseline_row <- subset(tuning_results, Run == 10)

nn_baseline <- runs[[10]]$model
baseline_threshold <- baseline_row$Threshold

baseline_valid_score <- runs[[10]]$valid_score

baseline_valid_cm <- evaluate_nn(
  y_valid,
  baseline_valid_score,
  threshold = baseline_threshold
)

baseline_valid_cm$table
baseline_row