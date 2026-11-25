# red flag: 1994 모델과 1995 모델 중요도 비교 -> 공통 상위 변수의 고위험 범주를 1996에서 확인
importance_table <- function(model) {
  imp <- sort(model$importance, decreasing = TRUE)
  data.frame(Variable = names(imp), Importance = round(unname(imp), 2), Rank = seq_along(imp))
}

imp_basic_94 <- importance_table(final_basic_model)
imp_ext_94 <- importance_table(final_ext_model)

head(imp_basic_94, 10)
head(imp_ext_94, 10)

png(file = "results/figures/boosting_importance_basic.png", width = 700, height = 600)
par(mar = c(5, 12, 4, 2))
barplot(rev(head(imp_basic_94$Importance, 15)), names.arg = rev(head(imp_basic_94$Variable, 15)),
        horiz = TRUE, las = 1, col = "gray60",
        main = "Boosting variable importance (Basic, trained on 1994)", xlab = "Relative importance (%)")
dev.off()

png(file = "results/figures/boosting_importance_extended.png", width = 700, height = 600)
par(mar = c(5, 12, 4, 2))
barplot(rev(head(imp_ext_94$Importance, 15)), names.arg = rev(head(imp_ext_94$Variable, 15)),
        horiz = TRUE, las = 1, col = "steelblue",
        main = "Boosting variable importance (Extended, trained on 1994)", xlab = "Relative importance (%)")
dev.off()

# 같은 설정으로 1995 데이터 학습 (중요도 비교용)
model_ext_95 <- fit_boost(valid_ext.df, final_ext$maxdepth, final_ext$mfinal, seed = 99)
imp_ext_95 <- importance_table(model_ext_95)

importance_compare <- merge(
  imp_ext_94[, c("Variable", "Importance", "Rank")],
  imp_ext_95[, c("Variable", "Importance", "Rank")],
  by = "Variable", suffixes = c("_1994", "_1995")
)
importance_compare <- importance_compare[order(importance_compare$Rank_1994), ]
print(importance_compare, row.names = FALSE)

top_n <- 10
stable_vars <- importance_compare$Variable[
  importance_compare$Rank_1994 <= top_n & importance_compare$Rank_1995 <= top_n &
    importance_compare$Importance_1994 > 0 & importance_compare$Importance_1995 > 0
]
stable_vars

# 범주별 적발률 (1994, 1995 모두 Lift >= 1.5, 청구 30건 이상)
all_years <- rbind(
  cbind(train_ext.df, Year = 1994),
  cbind(valid_ext.df, Year = 1995),
  cbind(test_ext.df, Year = 1996)
)
all_years$y <- as.integer(as.character(all_years$FraudFound_P))

flag_vars <- setdiff(stable_vars, "Age")

level_rates <- do.call(rbind, lapply(flag_vars, function(v) {
  do.call(rbind, lapply(c(1994, 1995, 1996), function(yr) {
    d <- all_years[all_years$Year == yr, ]
    lev <- as.character(d[[v]])
    agg <- aggregate(d$y, by = list(Level = lev), FUN = function(z) c(n = length(z), rate = mean(z)))
    data.frame(Variable = v, Level = agg$Level, Year = yr,
               Claims = agg$x[, "n"], Fraud_Rate = agg$x[, "rate"],
               Lift = agg$x[, "rate"] / mean(d$y))
  }))
}))

wide <- reshape(level_rates, idvar = c("Variable", "Level"), timevar = "Year", direction = "wide")

lift_cut <- 1.5
min_claims <- 30
red_flags <- subset(
  wide,
  Lift.1994 >= lift_cut & Lift.1995 >= lift_cut &
    Claims.1994 >= min_claims & Claims.1995 >= min_claims
)
red_flags$Valid_in_1996 <- red_flags$Lift.1996 >= lift_cut
red_flags <- red_flags[order(-red_flags$Lift.1995), c(
  "Variable", "Level",
  "Claims.1994", "Fraud_Rate.1994", "Lift.1994",
  "Claims.1995", "Fraud_Rate.1995", "Lift.1995",
  "Claims.1996", "Fraud_Rate.1996", "Lift.1996", "Valid_in_1996"
)]

print(red_flags, digits = 3, row.names = FALSE)

write.csv(importance_compare, "results/test/boosting_importance_1994_vs_1995.csv", row.names = FALSE)
write.csv(red_flags, "results/test/boosting_redflags.csv", row.names = FALSE)
