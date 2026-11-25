######### 4-oversampling.r : [결정 2] 불균형을 맞출까? extended 원본 vs extended oversampling #########
# train 의 사기(1) 행을 복원추출로 늘려 정상(0)과 같은 수로 맞춘다. 
# 비교 기준 : ROC curve 와 AUC (곡선 자체가 좋아지는가?) + cutoff 0.5 에서 민감도 / 특이도가 어떻게 바뀌는가?


# 4-1. extended train 을 oversampling
set.seed(99)
fraud.index <- which(ext.train.df$FraudFound_P == "1")
normal.index <- which(ext.train.df$FraudFound_P == "0")
over.index <- c(normal.index, sample(fraud.index, length(normal.index), replace = TRUE))

ext.over.df <- ext.train.df[over.index, ]
summary(ext.over.df$FraudFound_P)    # 정상 5733, 사기 5733

nb.ext.over <- naiveBayes(FraudFound_P ~ ., data = ext.over.df)
prob.ext.over <- predict(nb.ext.over, newdata = ext.valid.df, type = "raw")[ , 2]


# 4-2. ROC curve 와 AUC 비교
ROC.ext.over <- roc(actual.valid, prob.ext.over)
auc(ROC.ext)
auc(ROC.ext.over)

plot(ROC.ext, col = "red", main = "ROC Curve - extended: original vs oversampling (valid 1995)")
lines(ROC.ext.over, col = "darkgreen", lty = 2)
legend("bottomright", legend = c("original", "oversampling"), col = c("red", "darkgreen"), lty = c(1, 2))
# 두 곡선이 거의 겹친다 -> 곡선(=AUC) 자체는 좋아지지 않는다.


# 4-3. cutoff 0.5 에서 민감도 / 특이도 비교 : 원본 vs oversampling

pred.ext <- predict(nb.ext, newdata = ext.valid.df)
pred.ext.over <- predict(nb.ext.over, newdata = ext.valid.df)

confusionMatrix(pred.ext, ext.valid.df$FraudFound_P, positive = "1")         # 원본
confusionMatrix(pred.ext.over, ext.valid.df$FraudFound_P, positive = "1")    # oversampling
# -> oversampling 하면 Sensitivity 는 크게 오르지만 (0.126 -> 0.748)
# Specificity 는 떨어진다 (0.959 -> 0.689).
# 4-2 에서 AUC 는 그대로였으므로 모델이 좋아진 것이 아니라, cutoff 를 낮춘 것과 같은 효과다.
# 그래서 oversampling 없이 원본으로 진행하고, 5-cutoff.r에서 cutoff 를 찾는다.