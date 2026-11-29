# tune maxdepth, mfinal with 1995 validation (기준: 상위 10% Lift)
depth_grid <- c(1, 2, 3, 5)
mfinal_grid <- c(50, 100, 200)

# cp 기본값(0.01)은 사기 비율이 낮아 분기가 전부 가지치기됨
# -> adabag가 분기가 생길 때까지 재추출을 반복하며 멈춤. cp = -1로 두고 maxdepth로 복잡도 조절
fit_boost <- function(train_df, maxdepth, mfinal, seed = 99) {
  set.seed(seed)
  boosting(
    FraudFound_P ~ ., data = train_df,
    mfinal = mfinal,
    control = rpart.control(maxdepth = maxdepth, cp = -1)
  )
}

# 트리 200개로 학습 후 앞의 50/100/200개만 사용
tune_boost <- function(train_df, valid_df, label, seed = 99) {
  actual <- as.integer(as.character(valid_df$FraudFound_P))
  rows <- list()
  scores <- list()

  for (d in depth_grid) {
    fit <- fit_boost(train_df, maxdepth = d, mfinal = max(mfinal_grid), seed = seed)

    for (m in mfinal_grid) {
      key <- paste0("d", d, "_m", m)
      score <- boost_score(fit, valid_df, n_trees = m)
      scores[[key]] <- score

      rows[[key]] <- data.frame(
        Condition = label,
        maxdepth = d,
        mfinal = m,
        t(lift_table(actual, score)),
        row.names = NULL
      )
    }
    log_step(label, " maxdepth = ", d, " done")
  }

  list(table = do.call(rbind, rows), scores = scores)
}

basic_tuning <- tune_boost(train.df, valid.df, "Basic")

print(basic_tuning$table, digits = 3, row.names = FALSE)

# Lift_10 동률이면 단순한 모델
pick_setting <- function(tab) {
  tab[order(-round(tab$Lift_10, 2), tab$maxdepth, tab$mfinal), ][1, ]
}

best_basic <- pick_setting(basic_tuning$table)
best_basic

# seed check (99, 123, 2026)
check_seeds <- c(99, 123, 2026)

seed_check <- function(train_df, valid_df, setting, label) {
  actual <- as.integer(as.character(valid_df$FraudFound_P))
  do.call(rbind, lapply(check_seeds, function(s) {
    fit <- fit_boost(train_df, setting$maxdepth, setting$mfinal, seed = s)
    log_step(label, " seed = ", s, " done")
    data.frame(
      Condition = label, Seed = s,
      maxdepth = setting$maxdepth, mfinal = setting$mfinal,
      t(lift_table(actual, boost_score(fit, valid_df))),
      row.names = NULL
    )
  }))
}

basic_seed_check <- seed_check(train.df, valid.df, best_basic, "Basic")
print(basic_seed_check, digits = 3, row.names = FALSE)
round(colMeans(basic_seed_check[, c("Lift_5", "Lift_10", "Lift_20", "AUC")]), 3)
