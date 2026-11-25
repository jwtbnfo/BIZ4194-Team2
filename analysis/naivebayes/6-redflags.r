######### 6-redflags.r : 연도별로 바뀌지 않는 레드플래그 (확률 table 비교) #########
# naive Bayes 확률 table 의 P(범주 | 사기) 와 P(범주 | 정상) 을 비교한다.
#   ratio = P(범주 | 사기) / P(범주 | 정상)  ->  1 보다 크면 사기 청구에서 더 자주 나오는 범주
# 1994 모델(nb.ext)과 1995 데이터로 같은 방식으로 만든 모델(nb.ext95)의 table 을 나란히 본다.
# (연도마다 나타난 범주가 조금 달라서 1994, 1995 ratio 를 한 줄씩 따로 출력한다.)
# 1996(test)은 여기서 쓰지 않는다.

nb.ext95 <- naiveBayes(FraudFound_P ~ ., data = ext.valid.df)

# 6-1. Fault (과실 주체)
nb.ext$tables$Fault
nb.ext95$tables$Fault
nb.ext$tables$Fault["1", ] / nb.ext$tables$Fault["0", ]     # 1994 ratio
nb.ext95$tables$Fault["1", ] / nb.ext95$tables$Fault["0", ]   # 1995 ratio

# 6-2. BasePolicy (보험 종류)
nb.ext$tables$BasePolicy
nb.ext95$tables$BasePolicy
nb.ext$tables$BasePolicy["1", ] / nb.ext$tables$BasePolicy["0", ]     # 1994 ratio
nb.ext95$tables$BasePolicy["1", ] / nb.ext95$tables$BasePolicy["0", ]   # 1995 ratio

# 6-3. VehicleCategory (차량 종류)
nb.ext$tables$VehicleCategory
nb.ext95$tables$VehicleCategory
nb.ext$tables$VehicleCategory["1", ] / nb.ext$tables$VehicleCategory["0", ]     # 1994 ratio
nb.ext95$tables$VehicleCategory["1", ] / nb.ext95$tables$VehicleCategory["0", ]   # 1995 ratio

# 6-4. AddressChange_Claim (청구 전 주소 변경)
nb.ext$tables$AddressChange_Claim
nb.ext95$tables$AddressChange_Claim
nb.ext$tables$AddressChange_Claim["1", ] / nb.ext$tables$AddressChange_Claim["0", ]     # 1994 ratio
nb.ext95$tables$AddressChange_Claim["1", ] / nb.ext95$tables$AddressChange_Claim["0", ]   # 1995 ratio

# 6-5. PastNumberOfClaims (과거 청구 횟수)
nb.ext$tables$PastNumberOfClaims
nb.ext95$tables$PastNumberOfClaims
nb.ext$tables$PastNumberOfClaims["1", ] / nb.ext$tables$PastNumberOfClaims["0", ]     # 1994 ratio
nb.ext95$tables$PastNumberOfClaims["1", ] / nb.ext95$tables$PastNumberOfClaims["0", ]   # 1995 ratio

# 범주별 건수 (건수가 너무 적은 범주의 ratio 는 믿기 어렵다)
table(ext.train.df$FraudFound_P, ext.train.df$AddressChange_Claim)
table(ext.valid.df$FraudFound_P, ext.valid.df$AddressChange_Claim)
