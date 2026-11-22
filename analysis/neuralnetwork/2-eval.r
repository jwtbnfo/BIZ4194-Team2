#train/valid predicted scores
train_score <- as.numeric(
  neuralnet::compute(nn_basic, x_train)$net.result
)

valid_score <- as.numeric(
  neuralnet::compute(nn_basic, x_valid)$net.result
)

# classify and eval normal/scam by 0.5
evaluate_nn <- function(actual, score, threshold = 0.5) {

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

train_cm <- evaluate_nn(y_train, train_score)
valid_cm <- evaluate_nn(y_valid, valid_score)

# confusion matrices
train_cm$table
valid_cm$table

# compare 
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

nn_results <- rbind(
  Train = get_metrics(train_cm),
  Validation = get_metrics(valid_cm)
)

round(nn_results, 4)

sum(valid_score >= 0.5)
tapply(valid_score, y_valid, summary)


# compare thresholds with current model
thresholds <- c(0.01, 0.03, 0.05, 0.075, 0.10, 0.15, 0.20, 0.30, 0.50)

threshold_results <- do.call(
  rbind,
  lapply(thresholds, function(t) {

    cm <- evaluate_nn(y_valid, valid_score, threshold = t)

    data.frame(
      Threshold = t,
      t(get_metrics(cm)),
      Flagged = sum(valid_score >= t),
      TP = unname(cm$table["1", "1"]),
      FP = unname(cm$table["1", "0"]),
      FN = unname(cm$table["0", "1"]),
      row.names = NULL
    )
  })
)

print(threshold_results, digits = 4, row.names = FALSE)

# check if scores are focused on decimal
head(
  sort(table(round(valid_score, 6)), decreasing = TRUE),
  10
)