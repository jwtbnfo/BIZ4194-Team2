######### 7-test1996.r : 최종 평가 (final.cutoff 를 정한 뒤 마지막에 한 번만 실행) #########
# 테스트 결과를 본 뒤에는 설정을 바꾸지 않는다.

# 7-1. valid 에서 정한 cutoff : 5-1 ext.cutoff.df 에서 profit 이 가장 컸던 cutoff
#      (1995 valid 기준 0.1 에서 최대. 5번 결과가 다르게 나오면 그 값으로 고쳐 적기)
final.cutoff <- 0.1


# 7-2. test data 불러오기 + 1-2 와 같은 변환
test.df <- read.csv("basic_test_factor.csv", na.strings = "")
ext.test.df <- read.csv("extended_test_factor.csv", na.strings = "")

test.df <- test.df[ , -c(1, 2)]
ext.test.df <- ext.test.df[ , -c(1, 2)]

test.df$Age <- ceiling(test.df$Age / 10)
ext.test.df$Age <- ceiling(ext.test.df$Age / 10)

for (i in 1:dim(test.df)[2]) {
  test.df[ , i] <- factor(test.df[ , i])
}
for (i in 1:dim(ext.test.df)[2]) {
  ext.test.df[ , i] <- factor(ext.test.df[ , i])
}


# 7-3. 예측 (1994 train 으로 학습한 nb.basic, nb.ext 를 그대로 사용)
actual.test <- ifelse(test.df$FraudFound_P == "1", 1, 0)
test.prob.basic <- predict(nb.basic, newdata = test.df, type = "raw")[ , 2]
test.prob.ext <- predict(nb.ext, newdata = ext.test.df, type = "raw")[ , 2]

auc(roc(actual.test, test.prob.basic))
auc(roc(actual.test, test.prob.ext))


# 7-4. 정해 둔 cutoff 에서의 confusion matrix 와 순이익 (extended 모델)
test.class.ext <- factor(ifelse(test.prob.ext >= final.cutoff, "1", "0"), levels = c("0", "1"))
cm.test <- confusionMatrix(test.class.ext, ext.test.df$FraudFound_P, positive = "1")
cm.test

test.flagged <- sum(test.class.ext == "1")
round(c(ratio = test.flagged / length(actual.test), flagged = test.flagged, found = cm.test$table[2, 2],
        profit = saving * cm.test$table[2, 2] - cost * test.flagged), 3)

# basic 모델도 같은 cutoff 로 비교
test.class.basic <- factor(ifelse(test.prob.basic >= final.cutoff, "1", "0"), levels = c("0", "1"))
cm.test.basic <- confusionMatrix(test.class.basic, test.df$FraudFound_P, positive = "1")
c(flagged = sum(test.class.basic == "1"), found = cm.test.basic$table[2, 2],
  profit = saving * cm.test.basic$table[2, 2] - cost * sum(test.class.basic == "1"))


# 7-5. 레드플래그가 1996 에도 유지되는지 확인 (6번과 같은 방식)
nb.ext96 <- naiveBayes(FraudFound_P ~ ., data = ext.test.df)
nb.ext96$tables$Fault["1", ] / nb.ext96$tables$Fault["0", ]
nb.ext96$tables$BasePolicy["1", ] / nb.ext96$tables$BasePolicy["0", ]
nb.ext96$tables$VehicleCategory["1", ] / nb.ext96$tables$VehicleCategory["0", ]
nb.ext96$tables$AddressChange_Claim["1", ] / nb.ext96$tables$AddressChange_Claim["0", ]
nb.ext96$tables$PastNumberOfClaims["1", ] / nb.ext96$tables$PastNumberOfClaims["0", ]
