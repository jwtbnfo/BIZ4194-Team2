######### 3-extended.r : [결정 1] 어떤 변수를 쓸까? basic vs extended (valid 1995) #########
# basic    = 청구 접수 시점에 아는 정보만
# extended = basic + 재평가 시점 정보 4개 추가(Fault, NumberOfSuppliments, PoliceReportFiled, WitnessPresent)
# 비교 기준 : ROC curve 와 AUC


# 3-1. extended 데이터 불러오기
ext.train.df <- read.csv("extended_train_factor.csv", na.strings = "")
ext.valid.df <- read.csv("extended_valid_factor.csv", na.strings = "")

ext.train.df <- ext.train.df[ , -c(1, 2)]     # claim_id, Year 빼기
ext.valid.df <- ext.valid.df[ , -c(1, 2)]

ext.train.df$Age <- ceiling(ext.train.df$Age / 10)
ext.valid.df$Age <- ceiling(ext.valid.df$Age / 10)

for (i in 1:dim(ext.train.df)[2]) {
  ext.train.df[ , i] <- factor(ext.train.df[ , i])
  ext.valid.df[ , i] <- factor(ext.valid.df[ , i])
}
dim(ext.train.df)    # 6142 29
dim(ext.valid.df)    # 5195 29


# 3-2. basic / extended 모델
nb.basic <- fraud.nb  # 1-train.r에서 학습한 모델

nb.ext <- naiveBayes(FraudFound_P ~ ., data = ext.train.df)

prob.basic <- predict(nb.basic, newdata = valid.df, type = "raw")[ , 2]
prob.ext <- predict(nb.ext, newdata = ext.valid.df, type = "raw")[ , 2]


# 3-3. ROC curve 와 AUC 비교
actual.valid <- ifelse(valid.df$FraudFound_P == "1", 1, 0)
ROC.basic <- roc(actual.valid, prob.basic)
ROC.ext <- roc(actual.valid, prob.ext)
auc(ROC.basic)
auc(ROC.ext)

plot(ROC.basic, col = "blue", main = "ROC Curve - basic vs extended (valid 1995)")
lines(ROC.ext, col = "red")
legend("bottomright", legend = c("NB basic", "NB extended"), col = c("blue", "red"), lty = 1)
# extended 의 AUC 가 더 높다 -> 이후 단계는 extended 로 진행한다.


# 3-4. valid 결과 저장 (claim_id, actual, score)
write.csv(data.frame(claim_id = basic.valid.df$claim_id, actual = actual.valid, score = prob.basic),
          "nb_basic_valid_scores.csv", row.names = FALSE)
write.csv(data.frame(claim_id = basic.valid.df$claim_id, actual = actual.valid, score = prob.ext),
          "nb_extended_valid_scores.csv", row.names = FALSE)
