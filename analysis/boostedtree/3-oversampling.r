# random oversampling: 1994 학습 데이터만 사기:정상 = 1:1 (검증/테스트는 원본 유지)
oversample_df <- function(train_df, seed = 99) {
  set.seed(seed)

  normal_idx <- which(train_df$FraudFound_P == "0")
  fraud_idx <- which(train_df$FraudFound_P == "1")

  oversampled_idx <- c(
    normal_idx,
    sample(fraud_idx, size = length(normal_idx), replace = TRUE)
  )
  oversampled_idx <- sample(oversampled_idx)

  out <- train_df[oversampled_idx, , drop = FALSE]
  rownames(out) <- NULL
  out
}

train_os.df <- oversample_df(train.df, seed = 99)
table(train_os.df$FraudFound_P)

basic_os_tuning <- tune_boost(train_os.df, valid.df, "Basic_OS")
print(basic_os_tuning$table, digits = 3, row.names = FALSE)

best_basic_os <- pick_setting(basic_os_tuning$table)
best_basic_os

os_seed_check <- function(train_df, valid_df, setting, label) {
  actual <- as.integer(as.character(valid_df$FraudFound_P))
  do.call(rbind, lapply(check_seeds, function(s) {
    os_df <- oversample_df(train_df, seed = s)
    fit <- fit_boost(os_df, setting$maxdepth, setting$mfinal, seed = s)
    log_step(label, " seed = ", s, " done")
    data.frame(
      Condition = label, Seed = s,
      maxdepth = setting$maxdepth, mfinal = setting$mfinal,
      t(lift_table(actual, boost_score(fit, valid_df))),
      row.names = NULL
    )
  }))
}

basic_os_seed_check <- os_seed_check(train.df, valid.df, best_basic_os, "Basic_OS")
print(basic_os_seed_check, digits = 3, row.names = FALSE)

seed_mean <- function(tab) {
  data.frame(
    Condition = tab$Condition[1], maxdepth = tab$maxdepth[1], mfinal = tab$mfinal[1],
    t(colMeans(tab[, c("Lift_5", "Lift_10", "Lift_20", "AUC")]))
  )
}

# original vs oversampling (seed 3개 평균)
os_compare_basic <- rbind(seed_mean(basic_seed_check), seed_mean(basic_os_seed_check))
print(os_compare_basic, digits = 3, row.names = FALSE)
