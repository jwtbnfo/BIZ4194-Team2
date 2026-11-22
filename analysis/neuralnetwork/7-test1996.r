# fix model and thresholds
# basic: size = 1, decay = 1, seed = 00, threshold = 0.09
# extended: size = 1, decay = 1, seed = 99, threshold = 0.11
final_basic_model <- runs[[10]]$model
final_basic_threshold <- 0.09

final_ext_model <- ext_runs[["99"]]$model
final_ext_threshold <- 0.11

# 1996 test data
x_test_basic <- as.data.frame(p$basic$test$x_nn)
x_test_ext <- as.data.frame(p$extended$test$x_nn)

names(x_test_basic) <- make.names(
  names(x_test_basic), unique = TRUE
)
names(x_test_ext) <- make.names(
  names(x_test_ext), unique = TRUE
)

y_test <- p$basic$test$y_numeric

stopifnot(
  identical(names(x_train), names(x_test_basic)),
  identical(names(x_train_ext), names(x_test_ext)),
  identical(y_test, p$extended$test$y_numeric),
  identical(p$basic$test$id, p$extended$test$id)
)

# prediction
test_score_basic <- as.numeric(
  predict(
    final_basic_model,
    as.matrix(x_test_basic),
    type = "raw"
  )
)

test_score_ext <- as.numeric(
  predict(
    final_ext_model,
    as.matrix(x_test_ext),
    type = "raw"
  )
)

# eval with fixed thresholds
test_cm_basic <- evaluate_nn(
  y_test, test_score_basic,
  threshold = final_basic_threshold
)

test_cm_ext <- evaluate_nn(
  y_test, test_score_ext,
  threshold = final_ext_threshold
)

test_cm_basic$table
test_cm_ext$table

# compare performances
valid_cm_basic_final <- evaluate_nn(
  y_valid, runs[[10]]$valid_score,
  threshold = final_basic_threshold
)

valid_cm_ext_final <- evaluate_nn(
  y_valid, ext_runs[["99"]]$valid_score,
  threshold = final_ext_threshold
)

final_results <- rbind(
  Basic_Validation = get_metrics(valid_cm_basic_final),
  Basic_Test = get_metrics(test_cm_basic),
  Extended_Validation = get_metrics(valid_cm_ext_final),
  Extended_Test = get_metrics(test_cm_ext)
)

round(final_results, 4)

# accuracy when predicting all normal
mean(y_test == 0)

c(
  Basic = sum(test_score_basic >= final_basic_threshold),
  Extended = sum(test_score_ext >= final_ext_threshold)
)