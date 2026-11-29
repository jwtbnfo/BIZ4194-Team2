######### 1-train.r : 데이터 불러오기 + 범주형 변환 + naive Bayes 학습 #########
# 사용 데이터 : basic_train_factor.csv (1994), basic_valid_factor.csv (1995)
# outcome : FraudFound_P (1 = 사기, 0 = 정상)
# train = 1994년, valid = 1995년, test = 1996년 (팀 공통 분할이므로 set.seed 필요 없음)

library(e1071)
library(caret)


# 1-1. 데이터 불러오기
basic.train.df <- read.csv("src/processed/basic_train_factor.csv", na.strings = "")
basic.valid.df <- read.csv("src/processed/basic_valid_factor.csv", na.strings = "")

dim(basic.train.df)               # 6142 27
dim(basic.valid.df)               # 5195 27
colSums(is.na(basic.train.df))    # 전처리에서 결측을 채웠으므로 모두 0


# 1-2. naive Bayes 용 범주형 변환
# naive Bayes 는 predictor 와 outcome 이 모두 범주형이어야 한다.
#  claim_id(1번째 열), Year(2번째 열) 는 식별/분할용이므로 -c(1, 2) 로 뺀다.
#  Age 는 ceiling() 으로 10살 단위 구간을 만든다.
#  WeekOfMonth, WeekOfMonthClaimed, DriverRating, Deductible, Age_missing 은 숫자처럼 보이지만 범주이므로 factor 로 바꾼다.

train.df <- basic.train.df[ , -c(1, 2)]
valid.df <- basic.valid.df[ , -c(1, 2)]

train.df$Age <- ceiling(train.df$Age / 10)
valid.df$Age <- ceiling(valid.df$Age / 10)

for (i in 1:dim(train.df)[2]) {
  train.df[ , i] <- factor(train.df[ , i])
  valid.df[ , i] <- factor(valid.df[ , i])
}

str(train.df)
summary(train.df$FraudFound_P)    # 정상 5733, 사기 409


# 1-3. naive Bayes 실행 
fraud.nb <- naiveBayes(FraudFound_P ~ ., data = train.df)
fraud.nb

# 확률 table 이 prop.table(margin = 1) 결과와 같은지 확인 
prop.table(table(train.df$FraudFound_P, train.df$BasePolicy), margin = 1)
fraud.nb$tables$BasePolicy

# 사기 청구에서 한 번도 나오지 않은 범주 확인 (확률 0 -> 한계)
table(train.df$FraudFound_P, train.df$Make)


# 1-4. valid data 예측 (확률 / class)
pred.prob <- predict(fraud.nb, newdata = valid.df, type = "raw")
pred.class <- predict(fraud.nb, newdata = valid.df)

df <- data.frame(actual = valid.df$FraudFound_P, predicted = pred.class, pred.prob)
head(df, n = 10)
