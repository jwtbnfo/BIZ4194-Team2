# fix model settings (1995 검증으로 결정, 1996 결과 보고 변경 X)
# basic: maxdepth = 3, mfinal = 50, original training data
# extended: maxdepth = 3, mfinal = 100, original training data
# 오버샘플링: basic은 오히려 하락, extended는 개선폭(Lift_10 +0.14)이 seed 변동 범위 안 -> 미사용
final_basic <- list(maxdepth = 3, mfinal = 50)
final_ext <- list(maxdepth = 3, mfinal = 100)

stopifnot(
  final_basic$maxdepth == best_basic$maxdepth,
  final_basic$mfinal == best_basic$mfinal,
  final_ext$maxdepth == best_ext$maxdepth,
  final_ext$mfinal == best_ext$mfinal
)

final_basic_model <- fit_boost(train.df, final_basic$maxdepth, final_basic$mfinal, seed = 99)
final_ext_model <- fit_boost(train_ext.df, final_ext$maxdepth, final_ext$mfinal, seed = 99)

valid_score_basic <- boost_score(final_basic_model, valid.df)
valid_score_ext <- boost_score(final_ext_model, valid_ext.df)

stopifnot(
  isTRUE(all.equal(valid_score_basic,
                   basic_tuning$scores[[paste0("d", final_basic$maxdepth, "_m", final_basic$mfinal)]])),
  isTRUE(all.equal(valid_score_ext,
                   ext_tuning$scores[[paste0("d", final_ext$maxdepth, "_m", final_ext$mfinal)]]))
)

# 1. threshold: 1995 검증에서 F1 최대
f1_by_threshold <- function(actual, score) {
  thresholds <- sort(unique(score))
  tp <- vapply(thresholds, function(th) sum(actual[score >= th]), numeric(1))
  flagged <- vapply(thresholds, function(th) sum(score >= th), numeric(1))
  precision <- tp / flagged
  recall <- tp / sum(actual)
  data.frame(
    Threshold = thresholds, Flagged = flagged, TP = tp,
    Precision = precision, Recall = recall,
    F1 = ifelse(tp == 0, 0, 2 * precision * recall / (precision + recall))
  )
}

threshold_basic <- f1_by_threshold(y_valid, valid_score_basic)
threshold_ext <- f1_by_threshold(y_valid, valid_score_ext)

final_basic_threshold <- threshold_basic$Threshold[which.max(threshold_basic$F1)]
final_ext_threshold <- threshold_ext$Threshold[which.max(threshold_ext$F1)]

print(threshold_basic[which.max(threshold_basic$F1), ], digits = 4, row.names = FALSE)
print(threshold_ext[which.max(threshold_ext$F1), ], digits = 4, row.names = FALSE)

# 2. 1996 test data
test.df <- make_df(p$basic$test)
test_ext.df <- make_df(p$extended$test)
y_test <- p$basic$test$y_numeric

stopifnot(
  identical(names(train.df), names(test.df)),
  identical(names(train_ext.df), names(test_ext.df)),
  identical(y_test, p$extended$test$y_numeric),
  identical(p$basic$test$id, p$extended$test$id)
)

test_score_basic <- boost_score(final_basic_model, test.df)
test_score_ext <- boost_score(final_ext_model, test_ext.df)

test_cm_basic <- evaluate_boost(y_test, test_score_basic, threshold = final_basic_threshold)
test_cm_ext <- evaluate_boost(y_test, test_score_ext, threshold = final_ext_threshold)

test_cm_basic$table
test_cm_ext$table

valid_cm_basic <- evaluate_boost(y_valid, valid_score_basic, threshold = final_basic_threshold)
valid_cm_ext <- evaluate_boost(y_valid, valid_score_ext, threshold = final_ext_threshold)

final_results <- rbind(
  Basic_Validation = get_metrics(valid_cm_basic),
  Basic_Test = get_metrics(test_cm_basic),
  Extended_Validation = get_metrics(valid_cm_ext),
  Extended_Test = get_metrics(test_cm_ext)
)

round(final_results, 4)

count_table <- function(cm) {
  c(
    Flagged = unname(cm$table["1", "0"] + cm$table["1", "1"]),
    TP = unname(cm$table["1", "1"]),
    FP = unname(cm$table["1", "0"]),
    FN = unname(cm$table["0", "1"]),
    TN = unname(cm$table["0", "0"])
  )
}

final_counts <- rbind(
  Basic_Validation = count_table(valid_cm_basic),
  Basic_Test = count_table(test_cm_basic),
  Extended_Validation = count_table(valid_cm_ext),
  Extended_Test = count_table(test_cm_ext)
)

final_counts

final_lift <- rbind(
  Basic_Validation = lift_table(y_valid, valid_score_basic),
  Basic_Test = lift_table(y_test, test_score_basic),
  Extended_Validation = lift_table(y_valid, valid_score_ext),
  Extended_Test = lift_table(y_test, test_score_ext)
)

round(final_lift, 3)

# accuracy when predicting all normal
mean(y_test == 0)

# 3. 비교 기준: 무작위 조사, 단순 규칙(Fault x BasePolicy)
# 단순 규칙 점수 = 1994년 (Fault, BasePolicy) 조합별 적발률
rule_table <- aggregate(
  cbind(Fraud_Rate = y_train) ~ Fault + BasePolicy,
  data = cbind(train_ext.df[, c("Fault", "BasePolicy")], y_train = y_train),
  FUN = mean
)
rule_table$Claims_1994 <- as.vector(table(train_ext.df$Fault, train_ext.df$BasePolicy)[
  cbind(as.character(rule_table$Fault), as.character(rule_table$BasePolicy))])
rule_table <- rule_table[order(-rule_table$Fraud_Rate), ]
print(rule_table, digits = 3, row.names = FALSE)

rule_score <- function(df) {
  key <- paste(df$Fault, df$BasePolicy)
  rate <- setNames(rule_table$Fraud_Rate, paste(rule_table$Fault, rule_table$BasePolicy))
  out <- unname(rate[key])
  out[is.na(out)] <- mean(y_train)
  out
}

valid_score_rule <- rule_score(valid_ext.df)
test_score_rule <- rule_score(test_ext.df)

random_topk <- function(actual, pcts = c(0.05, 0.10, 0.20)) {
  do.call(rbind, lapply(pcts, function(pct) {
    n_pick <- round(length(actual) * pct)
    data.frame(Top = paste0(pct * 100, "%"), Investigated = n_pick,
               Detected = n_pick * mean(actual), Lift = 1,
               Precision = mean(actual), Sensitivity = n_pick / length(actual))
  }))
}

compare_topk <- function(actual, scores) {
  out <- do.call(rbind, lapply(names(scores), function(nm) {
    tab <- if (is.null(scores[[nm]])) random_topk(actual) else topk_table(actual, scores[[nm]])
    cbind(Model = nm, tab)
  }))
  out[order(as.numeric(sub("%", "", out$Top)), match(out$Model, names(scores))), ]
}

topk_valid <- compare_topk(y_valid, list(
  Random = NULL,
  Rule_Fault_BasePolicy = valid_score_rule,
  Boosting_Basic = valid_score_basic,
  Boosting_Extended = valid_score_ext
))

topk_test <- compare_topk(y_test, list(
  Random = NULL,
  Rule_Fault_BasePolicy = test_score_rule,
  Boosting_Basic = test_score_basic,
  Boosting_Extended = test_score_ext
))

print(topk_valid, digits = 3, row.names = FALSE)
print(topk_test, digits = 3, row.names = FALSE)

c(Rule_Validation_AUC = as.numeric(pROC::auc(y_valid, valid_score_rule, quiet = TRUE)),
  Rule_Test_AUC = as.numeric(pROC::auc(y_test, test_score_rule, quiet = TRUE)))

# 4. 비용 조건별 최적 조사 비율
# 순이익 = r x 적발 건수 - 조사 건수 (조사비 1건 = 1)
# 1995 검증에서 최적 비율 결정 -> 1996에 같은 비율 적용
cumulative_tp <- function(actual, score) {
  ord <- order(score, decreasing = TRUE)
  sorted_actual <- actual[ord]
  sorted_score <- score[ord]
  cumsum(ave(sorted_actual, sorted_score))
}

r_grid <- c(5, 10, 13, 17, 20, 30)
cost_per_investigation <- 203

profit_by_r <- function(valid_actual, valid_score, test_actual, test_score, label) {
  curve_valid <- c(0, cumulative_tp(valid_actual, valid_score))
  curve_test <- c(0, cumulative_tp(test_actual, test_score))
  n_valid <- length(valid_actual)
  n_test <- length(test_actual)

  do.call(rbind, lapply(r_grid, function(r) {
    profit_valid <- r * curve_valid - (0:n_valid)
    best_n_valid <- which.max(profit_valid) - 1
    pct <- best_n_valid / n_valid
    n_test_pick <- round(pct * n_test)
    profit_test <- r * curve_test[n_test_pick + 1] - n_test_pick
    full_test <- r * sum(test_actual) - n_test

    data.frame(
      Model = label, r = r,
      Valid_Best_Pct = pct,
      Valid_Profit = max(profit_valid),
      Test_Investigated = n_test_pick,
      Test_Detected = curve_test[n_test_pick + 1],
      Test_Profit = profit_test,
      Test_Profit_USD = profit_test * cost_per_investigation,
      Test_Full_Investigation = full_test,
      Test_Full_Investigation_USD = full_test * cost_per_investigation,
      row.names = NULL
    )
  }))
}

profit_table <- rbind(
  profit_by_r(y_valid, valid_score_basic, y_test, test_score_basic, "Boosting_Basic"),
  profit_by_r(y_valid, valid_score_ext, y_test, test_score_ext, "Boosting_Extended"),
  profit_by_r(y_valid, valid_score_rule, y_test, test_score_rule, "Rule_Fault_BasePolicy")
)

print(profit_table, digits = 3, row.names = FALSE)

# 전수조사 손익분기 r
c(Breakeven_r_1995 = 1 / mean(y_valid), Breakeven_r_1996 = 1 / mean(y_test))

# 5. ROC curve & gain chart (1996 test)
dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)

roc_basic <- pROC::roc(y_test, test_score_basic, quiet = TRUE)
roc_ext <- pROC::roc(y_test, test_score_ext, quiet = TRUE)
roc_rule <- pROC::roc(y_test, test_score_rule, quiet = TRUE)

png(file = "results/figures/boosting_roc_test.png", width = 600, height = 600)
plot(roc_basic, col = "gray40", main = "Boosted Trees ROC (1996 test)")
plot(roc_ext, col = "blue", add = TRUE)
plot(roc_rule, col = "orange", lty = 2, add = TRUE)
legend("bottomright",
       c(paste("Basic, AUC =", round(pROC::auc(roc_basic), 3)),
         paste("Extended, AUC =", round(pROC::auc(roc_ext), 3)),
         paste("Rule (Fault x BasePolicy), AUC =", round(pROC::auc(roc_rule), 3))),
       col = c("gray40", "blue", "orange"), lty = c(1, 1, 2))
dev.off()

n_top10 <- round(length(y_test) * 0.10)
stopifnot(
  all.equal(cumulative_tp(y_test, test_score_ext)[n_top10] / n_top10 / mean(y_test),
            unname(lift_at(y_test, test_score_ext, 0.10))),
  all.equal(cumulative_tp(y_test, test_score_basic)[n_top10] / n_top10 / mean(y_test),
            unname(lift_at(y_test, test_score_basic, 0.10)))
)

png(file = "results/figures/boosting_gain_test.png", width = 600, height = 600)
plot(c(0, cumulative_tp(y_test, test_score_ext)) ~ c(0, seq_along(y_test)),
     xlab = "# cases", ylab = "Cumulative", main = "Boosted Trees Cumulative Gains Chart (1996 test)",
     type = "l", col = "blue")
lines(c(0, cumulative_tp(y_test, test_score_basic)) ~ c(0, seq_along(y_test)), col = "gray40")
lines(c(0, cumulative_tp(y_test, test_score_rule)) ~ c(0, seq_along(y_test)), col = "orange", lty = 2)
lines(c(0, sum(y_test)) ~ c(0, length(y_test)), lty = 3)
abline(v = round(length(y_test) * c(0.05, 0.10, 0.20)), col = "gray80", lty = 3)
legend("bottomright", c("Extended", "Basic", "Rule (Fault x BasePolicy)", "Random"),
       col = c("blue", "gray40", "orange", "black"), lty = c(1, 1, 2, 3))
dev.off()

# net profit curve (r = 13)
png(file = "results/figures/boosting_profit_test.png", width = 700, height = 500)
n_test <- length(y_test)
x_pct <- (0:n_test) / n_test * 100
plot(x_pct, 13 * c(0, cumulative_tp(y_test, test_score_ext)) - (0:n_test),
     type = "l", col = "blue", xlab = "Investigated claims (%)",
     ylab = "Net profit (unit = investigation cost)",
     main = "Net profit by investigation rate (r = 13, 1996 test)")
lines(x_pct, 13 * c(0, cumulative_tp(y_test, test_score_basic)) - (0:n_test), col = "gray40")
lines(x_pct, 13 * c(0, cumulative_tp(y_test, test_score_rule)) - (0:n_test), col = "orange", lty = 2)
lines(x_pct, 13 * (0:n_test) * mean(y_test) - (0:n_test), lty = 3)
abline(h = 0, col = "gray70")
legend("topright", c("Extended", "Basic", "Rule (Fault x BasePolicy)", "Random"),
       col = c("blue", "gray40", "orange", "black"), lty = c(1, 1, 2, 3))
dev.off()

# 6. save scores (claim_id, actual, score)
dir.create("results/validation", recursive = TRUE, showWarnings = FALSE)
dir.create("results/test", recursive = TRUE, showWarnings = FALSE)

write.csv(data.frame(claim_id = p$basic$valid$id, actual = y_valid, score = valid_score_basic),
          "results/validation/boosting_basic.csv", row.names = FALSE)
write.csv(data.frame(claim_id = p$extended$valid$id, actual = y_valid, score = valid_score_ext),
          "results/validation/boosting_extended.csv", row.names = FALSE)
write.csv(data.frame(claim_id = p$basic$test$id, actual = y_test, score = test_score_basic),
          "results/test/boosting_basic.csv", row.names = FALSE)
write.csv(data.frame(claim_id = p$extended$test$id, actual = y_test, score = test_score_ext),
          "results/test/boosting_extended.csv", row.names = FALSE)

write.csv(topk_test, "results/test/boosting_topk_comparison.csv", row.names = FALSE)
write.csv(profit_table, "results/test/boosting_profit_by_r.csv", row.names = FALSE)
