######### 2-eval.r : 기본 모델 평가 (confusion matrix, ROC/AUC, lift chart) #########
library(pROC)
library(gains)


# 2-1. confusion matrix : train vs valid (cutoff 0.5)
pred.class.train <- predict(fraud.nb, newdata = train.df)
confusionMatrix(pred.class.train, train.df$FraudFound_P, positive = "1")
confusionMatrix(pred.class, valid.df$FraudFound_P, positive = "1")
# 사기가 6% 뿐이라 모두 정상이라고 해도 Accuracy 가 94% -> Sensitivity 를 함께 본다.


# 2-2. ROC curve 와 AUC (pred.prob[ , 2] = 사기(1)일 확률)
ROC.fraud <- roc(ifelse(valid.df$FraudFound_P == "1", 1, 0), pred.prob[ , 2])
plot(ROC.fraud, col = "blue", main = "ROC Curve - Naive Bayes (valid 1995)")
auc(ROC.fraud)


# 2-3. lift chart (사기 확률이 높은 순서로 조사했을 때 누적 적발 수)
gain <- gains(ifelse(valid.df$FraudFound_P == "1", 1, 0), pred.prob[ , 2], groups = 10)
gain

plot(c(0, gain$cume.pct.of.total * sum(valid.df$FraudFound_P == "1")) ~ c(0, gain$cume.obs),
     xlab = "# cases", ylab = "Cumulative fraud cases", main = "Lift Chart - Naive Bayes (valid 1995)",
     type = "l")
lines(c(0, sum(valid.df$FraudFound_P == "1")) ~ c(0, dim(valid.df)[1]), lty = 2)
# cutoff 0.5 에서 Sensitivity 가 매우 낮다 -> 5-cutoff.r에서 cutoff 를 낮춰 본다.
