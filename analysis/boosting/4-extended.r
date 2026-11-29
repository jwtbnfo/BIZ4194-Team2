# extended data (Basic + Fault, NumberOfSuppliments, PoliceReportFiled, WitnessPresent)
train_ext.df <- make_df(p$extended$train)
valid_ext.df <- make_df(p$extended$valid)

stopifnot(
  identical(names(train_ext.df), names(valid_ext.df)),
  identical(y_train, p$extended$train$y_numeric),
  identical(y_valid, p$extended$valid$y_numeric),
  identical(p$basic$train$id, p$extended$train$id),
  identical(p$basic$valid$id, p$extended$valid$id)
)

dim(train_ext.df)
dim(valid_ext.df)

ext_tuning <- tune_boost(train_ext.df, valid_ext.df, "Extended")
print(ext_tuning$table, digits = 3, row.names = FALSE)

best_ext <- pick_setting(ext_tuning$table)
best_ext

ext_seed_check <- seed_check(train_ext.df, valid_ext.df, best_ext, "Extended")
print(ext_seed_check, digits = 3, row.names = FALSE)

# oversampling
train_ext_os.df <- oversample_df(train_ext.df, seed = 99)
ext_os_tuning <- tune_boost(train_ext_os.df, valid_ext.df, "Extended_OS")
print(ext_os_tuning$table, digits = 3, row.names = FALSE)

best_ext_os <- pick_setting(ext_os_tuning$table)
best_ext_os

ext_os_seed_check <- os_seed_check(train_ext.df, valid_ext.df, best_ext_os, "Extended_OS")
print(ext_os_seed_check, digits = 3, row.names = FALSE)

os_compare_ext <- rbind(seed_mean(ext_seed_check), seed_mean(ext_os_seed_check))
print(os_compare_ext, digits = 3, row.names = FALSE)

# basic vs extended
condition_compare <- rbind(seed_mean(basic_seed_check), seed_mean(ext_seed_check))
print(condition_compare, digits = 3, row.names = FALSE)
