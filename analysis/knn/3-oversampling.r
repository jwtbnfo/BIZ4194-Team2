# random oversampling (교수님 코멘트: 오버샘플링으로 불균형을 다루면 성능이 좋아지는지 확인)
# 학습 데이터(1994)의 사기 행만 복원추출해 정상과 1:1로 맞춘다.
# 검증·테스트 데이터의 사기 비율은 바꾸지 않는다. (신경망·의사결정나무 팀원과 같은 방식)
oversample <- function(train_x, train_y, seed = 99) {
  set.seed(seed)

  normal_idx <- which(train_y == 0)
  fraud_idx <- which(train_y == 1)

  oversampled_idx <- c(
    normal_idx,
    sample(fraud_idx, size = length(normal_idx), replace = TRUE)
  )
  oversampled_idx <- sample(oversampled_idx)

  list(
    x = train_x[oversampled_idx, , drop = FALSE],
    y = train_y[oversampled_idx]
  )
}

# 어떤 사기 행이 몇 번 복제되는지는 무작위라 결과가 seed에 따라 달라질 수 있다.
# 신경망 팀원이 구조 튜닝에 쓴 seed 3개(99, 123, 2026)로 반복하고 평균으로 판단한다.
# (신경망의 오버샘플링 비교는 seed 99 한 번이었다)
os_seeds <- c(99, 123, 2026)

tune_oversampling <- function(train_x, train_y, valid_x, valid_y, label) {
  per_seed <- list()

  for (s in os_seeds) {
    os <- oversample(train_x, train_y, seed = s)
    res <- tune_k(os$x, os$y, valid_x, valid_y, paste0(label, "_OS_seed", s))
    res$table$Seed <- s
    per_seed[[as.character(s)]] <- res$table
  }

  all_seeds <- do.call(rbind, per_seed)

  # k별 3개 seed 평균
  mean_table <- aggregate(
    cbind(Lift_5, Lift_10, Lift_20, AUC) ~ k,
    data = all_seeds,
    FUN = mean
  )
  mean_table$Condition <- paste0(label, "_OS")

  list(all_seeds = all_seeds, mean = mean_table)
}

os_example <- oversample(x_train, y_train, seed = 99)
table(os_example$y)

basic_os <- tune_oversampling(x_train, y_train, x_valid, y_valid, "Basic")

print(basic_os$mean, digits = 3, row.names = FALSE)

best_k_basic_os <- pick_k(basic_os$mean)

# original vs oversampling (각각 가장 좋은 k끼리 비교, 오버샘플링은 3개 seed 평균)
os_compare_basic <- rbind(
  basic_tuning$table[basic_tuning$table$k == best_k_basic,
                     c("Condition", "k", "Lift_5", "Lift_10", "Lift_20", "AUC")],
  basic_os$mean[basic_os$mean$k == best_k_basic_os,
                c("Condition", "k", "Lift_5", "Lift_10", "Lift_20", "AUC")]
)

print(os_compare_basic, digits = 3, row.names = FALSE)

# seed별로 가장 좋은 k와 그때의 Lift (결과가 seed에 따라 얼마나 흔들리는지 확인)
best_by_seed <- function(all_seeds) {
  do.call(rbind, lapply(split(all_seeds, all_seeds$Seed), function(tab) {
    tab[tab$k == pick_k(tab), c("Seed", "k", "Lift_5", "Lift_10", "Lift_20", "AUC")]
  }))
}

print(best_by_seed(basic_os$all_seeds), digits = 3, row.names = FALSE)
