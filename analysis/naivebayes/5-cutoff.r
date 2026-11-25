######### 5-cutoff.r : [결정 3] cutoff 를 몇으로 할까? (extended 원본, valid 1995) #########
# 선택 기준 : 순이익 (선행연구 Phua et al. : 사기 1건 적발 시 2,640$ 절감, 조사 1건 203$)

saving <- 2640
cost <- 203


# 5-1. cutoff 표
ext.cutoff.df <- data.frame(cutoff = c(0.05, seq(0.1, 0.9, 0.1)),
                            flagged = rep(0, 10), found = rep(0, 10), accuracy = rep(0, 10),
                            sensitivity = rep(0, 10), specificity = rep(0, 10),
                            precision = rep(0, 10), F1 = rep(0, 10), profit = rep(0, 10))

for (i in 1:10) {
  pred.cut <- factor(ifelse(prob.ext >= ext.cutoff.df[i, 1], "1", "0"), levels = c("0", "1"))
  cm <- confusionMatrix(pred.cut, ext.valid.df$FraudFound_P, positive = "1")
  ext.cutoff.df[i, 2] <- sum(pred.cut == "1")         # 사기로 찍은 = 조사할 청구 수 (TP + FP)
  ext.cutoff.df[i, 3] <- cm$table[2, 2]               # 그중 진짜 사기 (TP)
  ext.cutoff.df[i, 4] <- cm$overall[1]                # Accuracy
  ext.cutoff.df[i, 5] <- cm$byClass[1]                # Sensitivity
  ext.cutoff.df[i, 6] <- cm$byClass[2]                # Specificity
  ext.cutoff.df[i, 7] <- cm$byClass[3]                # Pos Pred Value (precision)
  ext.cutoff.df[i, 8] <- cm$byClass[7]                # F1
  ext.cutoff.df[i, 9] <- saving * ext.cutoff.df[i, 3] - cost * ext.cutoff.df[i, 2]   # 순이익
}
round(ext.cutoff.df, 3)    

ext.cutoff.df[which.max(ext.cutoff.df$profit), ]   
ext.cutoff.df[which.max(ext.cutoff.df$F1), ]       


# 5-2. 조사비가 바뀌면 가장 좋은 cutoff 도 바뀌는가?
cost.df <- data.frame(cost = c(100, 203, 400, 800), best.cutoff = rep(0, 4),
                      flagged = rep(0, 4), best.profit = rep(0, 4))
for (i in 1:4) {
  profit.i <- saving * ext.cutoff.df$found - cost.df[i, 1] * ext.cutoff.df$flagged
  cost.df[i, 2] <- ext.cutoff.df$cutoff[which.max(profit.i)]
  cost.df[i, 3] <- ext.cutoff.df$flagged[which.max(profit.i)]
  cost.df[i, 4] <- max(profit.i)
}
cost.df


# 5-3. 같은 cutoff 0.1 에서 basic 모델은? 
# [결정 1:extended사용]을 순이익으로도 확인
basic.cut <- factor(ifelse(prob.basic >= 0.1, "1", "0"), levels = c("0", "1"))
cm.basic <- confusionMatrix(basic.cut, valid.df$FraudFound_P, positive = "1")
round(c(flagged = sum(basic.cut == "1"), found = cm.basic$table[2, 2], 
        sensitivity = cm.basic$byClass[[1]], 
        profit = saving * cm.basic$table[2, 2] - cost * sum(basic.cut == "1")), 3)
