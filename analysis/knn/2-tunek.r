# tune k with 1995 validation data
# 기준: 검증 상위 10% Lift (의사결정나무 팀원과 같은 기준), 상위 5%·20% Lift와 AUC도 함께 기록
# 사기 비율이 6.66%라 k가 작으면 점수가 0 아니면 1에 가까워 순위를 매기기 어렵다.
# 그래서 수업 실습(k = 1~14)보다 넓은 범위까지 확인한다. 동점 다수결을 피하려고 홀수만 쓴다.
k_grid <- c(1, 3, 5, 7, 9, 15, 21, 31, 51, 75, 101, 151, 201)

tune_k <- function(train_x, train_y, valid_x, valid_y, label) {
  # 가장 큰 k로 이웃을 한 번 찾고, k마다 앞의 k개만 사용
  nbrs <- knn_neighbors(train_x, valid_x, train_y, max(k_grid))

  rows <- list()
  scores <- list()

  for (k in k_grid) {
    score <- score_from_neighbors(nbrs, train_y, k)
    scores[[as.character(k)]] <- score

    rows[[as.character(k)]] <- data.frame(
      Condition = label,
      k = k,
      t(lift_table(valid_y, score)),
      Distinct_Scores = length(unique(score)),
      row.names = NULL
    )
  }
  cat("Completed:", label, "\n")

  list(table = do.call(rbind, rows), scores = scores)
}

basic_tuning <- tune_k(x_train, y_train, x_valid, y_valid, "Basic")

print(basic_tuning$table, digits = 3, row.names = FALSE)

# 상위 10% Lift가 가장 높은 k (소수 둘째 자리까지 같으면 작은 k)
pick_k <- function(tab) {
  tab$k[order(-round(tab$Lift_10, 2), tab$k)][1]
}

best_k_basic <- pick_k(basic_tuning$table)
best_k_basic

subset(basic_tuning$table, k == best_k_basic)
