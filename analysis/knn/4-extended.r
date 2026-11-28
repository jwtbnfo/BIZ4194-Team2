# call extended data (Basic + Fault, NumberOfSuppliments, PoliceReportFiled, WitnessPresent)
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

# same tuning procedure as Basic
ext_tuning <- tune_k(x_train_ext, y_train, x_valid_ext, y_valid, "Extended")
print(ext_tuning$table, digits = 3, row.names = FALSE)

best_k_ext <- pick_k(ext_tuning$table)
best_k_ext

# oversampling check for Extended as well (seed 3개 평균)
ext_os <- tune_oversampling(x_train_ext, y_train, x_valid_ext, y_valid, "Extended")
print(ext_os$mean, digits = 3, row.names = FALSE)

best_k_ext_os <- pick_k(ext_os$mean)

os_compare_ext <- rbind(
  ext_tuning$table[ext_tuning$table$k == best_k_ext,
                   c("Condition", "k", "Lift_5", "Lift_10", "Lift_20", "AUC")],
  ext_os$mean[ext_os$mean$k == best_k_ext_os,
              c("Condition", "k", "Lift_5", "Lift_10", "Lift_20", "AUC")]
)

print(os_compare_ext, digits = 3, row.names = FALSE)
print(best_by_seed(ext_os$all_seeds), digits = 3, row.names = FALSE)

# 정보 조건 비교 (같은 k 후보 중 각자 가장 좋은 k)
condition_compare <- rbind(
  subset(basic_tuning$table, k == best_k_basic),
  subset(ext_tuning$table, k == best_k_ext)
)

print(condition_compare, digits = 3, row.names = FALSE)
