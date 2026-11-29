# 자동차 보험 청구 사기 탐지

**BIZ4194 · 2026 Fall · Team 2**

자동차 보험 청구 데이터를 이용하여 사기 여부를 예측하고, 6개 머신러닝 모델의 탐지 성능과 조사 효율을 비교하는 프로젝트입니다.

클래스 불균형, 예측 시점에 확보되는 정보, 연도에 따른 일반화 성능을 함께 고려합니다.

## 1. 데이터 및 분석 목적

- **데이터:** Vehicle Claim Fraud Detection
- **출처:** [Kaggle](https://www.kaggle.com/datasets/shivamb/vehicle-claim-fraud-detection)
- **원본 규모:** 15,420건, 33개 열
- **정답 변수:** `FraudFound_P`
  - `0`: 정상 청구
  - `1`: 사기 청구

본 프로젝트는 다음 질문을 중심으로 분석합니다.

1. 어떤 모델이 실제 사기를 효과적으로 탐지하는가?
2. 추가 정보를 사용할 때 탐지 성능이 개선되는가?
3. 오버샘플링과 분류 기준 조정이 불균형 문제에 도움이 되는가?
4. 제한된 청구만 조사할 때 무작위 조사보다 효율적인가?
5. 과거 연도로 학습한 모델이 새로운 연도에서도 성능을 유지하는가?

## 2. 데이터 분할 및 정보 조건

### 연도별 분할

| 구분 | 연도 | 청구 건수 | 용도 |
|---|---|---:|---|
| Train | 1994 | 6,142 | 모델 학습 |
| Validation | 1995 | 5,195 | 모델 설정 및 분류 기준 선택 |
| Test | 1996 | 4,083 | 최종 성능 평가 |

전처리 기준과 모델 설정은 학습·검증 데이터에서 결정합니다. 테스트 결과를 이용하여 모델 설정이나 분류 기준을 다시 선택하지 않습니다.

`Year`의 사고·청구 기준에 관한 원자료 정의는 별도 확인이 필요하며, 본 분석에서는 제공된 값을 분할 기준으로 사용합니다.

### 정보 조건

| 조건 | 설명 | 신경망·kNN용 입력 열 수 |
|---|---|---:|
| Basic | 접수 시 사용 가능하다고 가정한 기본 정보 | 120 |
| Extended | Basic에 추가 정보 4개 포함 | 130 |

Extended에 추가되는 변수는 다음과 같습니다.

- `Fault`
- `NumberOfSuppliments`
- `PoliceReportFiled`
- `WitnessPresent`

입력 열 수는 원핫 인코딩과 학습 데이터의 상수 열 제거 이후의 값입니다.

정보 확보 시점은 분석상의 가정입니다. Extended 모델의 실제 활용 가능성은 예측 시점에 추가 정보가 확보되어 있는지에 따라 달라집니다.

## 3. 공통 전처리

모든 모델은 공통 전처리 결과를 기반으로 분석합니다.

- `Age = 0`은 미상으로 가정하여 학습 중앙값으로 대체하고 `Age_missing`을 추가합니다.
- `MonthClaimed`, `DayOfWeekClaimed`의 `0`은 미상으로 처리합니다.
- `none`, `no change`와 같은 의미 있는 범주는 유지합니다.
- 미상·새 범주는 `__UNKNOWN__`으로 처리합니다.
- 정답, 식별자 및 분할용 변수인 `FraudFound_P`, `PolicyNumber`, `RepNumber`, `Year`는 입력에서 제외합니다.
- 기본 설정에서는 `Month`, `MonthClaimed`도 제외합니다.
- 결측값 대체, 범주 목록, 상수 열 제거 및 표준화 기준은 1994년 학습 데이터에서만 결정합니다.

모델 특성에 따라 두 가지 입력 형식을 제공합니다.

| 입력 | 내용 | 사용 모델 |
|---|---|---|
| `x_factor` | 범주형 factor 및 원래 규모의 수치형 변수 | Naive Bayes, Tree, RF, Boosting |
| `x_nn` | 원핫 인코딩 및 Age·Deductible 표준화 | kNN, Neural Network |

Naive Bayes에서는 추가로 Age를 구간화하고 예측 변수를 범주형으로 변환합니다.

RDS에는 factor 수준과 변환 기준이 보존됩니다. CSV는 열람·공유용이며, 모델 입력에는 가능한 한 RDS를 사용합니다.

## 4. 비교 모델 및 평가 기준

| 모델 | 주요 비교 항목 |
|---|---|
| Naive Bayes | 정보 조건, 오버샘플링, 분류 기준, 범주별 사기 관련성 |
| kNN | 이웃 수, 정보 조건, 오버샘플링 |
| Decision Tree | 복잡도, 최소 노드 크기, 깊이, 해석 가능한 규칙 |
| Random Forest | mtry, 노드 크기, 나무 수, seed 안정성, 변수 중요도 |
| Boosted Trees | 트리 깊이, 반복 수, 오버샘플링, 조사 효율 |
| Neural Network | 은닉 노드 수, 가중치 규제, seed 안정성, 오버샘플링 |

### 평가 지표

사기(`1`)를 positive class로 지정합니다.

| 지표 | 의미 |
|---|---|
| Recall | 실제 사기 중 탐지한 비율 |
| Precision | 사기로 예측한 청구 중 실제 사기 비율 |
| F1 | Precision과 Recall의 조화평균 |
| Specificity | 실제 정상 중 정상으로 분류한 비율 |
| Balanced Accuracy | Recall과 Specificity의 평균 |
| ROC-AUC | 분류 기준 전반에 걸친 점수의 구분 성능 |
| Lift@5%·10%·20% | 점수 상위 청구의 사기 비율을 전체 사기 비율과 비교 |
| Flagged | 조사 대상으로 분류한 청구 건수 |

모델별 설정 선택 기준에는 차이가 있습니다. 신경망은 검증 F1과 안정성, kNN·Tree·RF·Boosting은 주로 검증 Lift, Naive Bayes는 AUC와 비용 가정에 따른 순이익을 활용합니다.

따라서 모델별 선택 기준을 구분하여 해석하며, Accuracy만으로 우열을 판단하지 않습니다.

## 5. 저장소 구조

| 경로 | 내용 |
|---|---|
| `data/1-preprocess.r` | 공통 전처리 함수 및 실행 코드 |
| `src/raw/` | 원본 데이터 |
| `src/processed/` | 전처리 RDS, 모델별 입력 CSV, 품질 검사 기록 |
| `analysis/naivebayes/` | Naive Bayes 분석 |
| `analysis/knn/` | kNN 분석 |
| `analysis/decisiontree/` | Decision Tree 분석 |
| `analysis/randomforest/` | Random Forest 분석 |
| `analysis/boosting/` | Boosted Trees 분석 |
| `analysis/neuralnetwork/` | Neural Network 분석 |
| `results/validation/` | 검증 데이터 예측 결과 |
| `results/test/` | 테스트 예측 및 관련 분석 결과 |
| `results/figures/` | ROC, Gains, 중요도 등 그림 |
| `results/randomforest/` | Random Forest 튜닝 및 성능 기록 |

## 6. 실행 방법

### 환경 준비

R과 RStudio를 사용합니다. 아래 명령은 R 콘솔에서 실행합니다.

```r
install.packages(c(
  "e1071",
  "caret",
  "pROC",
  "gains",
  "FNN",
  "rpart",
  "rpart.plot",
  "ranger",
  "adabag",
  "neuralnet",
  "nnet"
))
```

저장소를 내려받습니다.

```bash
git clone https://github.com/jwtbnfo/BIZ4194-Team2.git
cd BIZ4194-Team2
```

RStudio의 작업 폴더를 저장소 루트인 `BIZ4194-Team2`로 설정합니다.

```r
getwd()
file.exists("src/raw/fraud_oracle.csv")
file.exists("src/processed/preprocessed_claims.rds")
```

### 공통 전처리

저장된 전처리 결과를 사용할 수 있습니다. 원본에서 다시 생성하려면 다음을 실행합니다.

```r
source("data/1-preprocess.r")
prepared <- preprocess_claims()
```

터미널에서는 다음과 같이 실행합니다.

```bash
Rscript data/1-preprocess.r
```

출력 경로는 `src/processed/`입니다.

### 모델별 실행

각 모델은 **새 R 세션에서 개별 실행**하는 것을 권장합니다. 서로 다른 모델 코드에서 같은 객체·함수 이름을 사용하기 때문입니다.

| 모델 | 저장소 루트 기준 실행 명령 |
|---|---|
| kNN | `source("analysis/knn/0-execute.r")` |
| Decision Tree | `source("analysis/decisiontree/tree_fraud.r", print.eval = TRUE)` |
| Random Forest | `source("analysis/randomforest/0-execute.r")` |
| Boosted Trees | `source("analysis/boosting/0-execute.r")` |
| Neural Network | `source("analysis/neuralnetwork/0-execute.r")` |

각 `0-execute.r`은 해당 폴더의 분석 단계를 순서대로 실행합니다. 전체 실행에는 튜닝과 테스트 평가가 포함됩니다.

**Naive Bayes 실행 참고:** 현재 코드는 스크립트와 입력 CSV를 현재 작업 폴더에서 찾습니다. 저장소 루트에서 실행하려면 `0-execute.r`의 스크립트 경로와 각 단계의 CSV 경로를 실제 저장소 위치에 맞게 수정해야 합니다.

## 7. 예측 결과 형식

공통 예측 CSV의 열은 다음과 같습니다.

| 열 | 설명 |
|---|---|
| `claim_id` | 원본 청구와 연결하기 위한 식별자 |
| `actual` | 실제 사기 여부, 0 또는 1 |
| `score` | 사기 클래스에 대한 모델 점수 |

예시 파일:

- `results/test/tree_basic.csv`
- `results/test/knn_extended.csv`
- `results/test/rf_extended.csv`
- `results/test/boosting_extended.csv`

신경망 결과는 현재 실행 시 콘솔에서 확인할 수 있습니다. Naive Bayes는 검증 점수를 별도 CSV로 저장합니다.

모델 점수는 순위 또는 분류에 사용하며, 별도의 확률 보정 검증 없이 실제 사기 발생 확률로 단정하지 않습니다.

## 8. 해석 시 유의사항

- 테스트 데이터는 정상 청구가 약 94.78%이므로, 모든 청구를 정상으로 예측해도 높은 Accuracy를 얻습니다.
- 분류 기준을 낮추면 Recall이 증가하는 대신 조사량과 정상 오탐도 증가할 수 있습니다.
- 검증 대비 테스트 성능 하락은 새로운 연도에 대한 일반화의 한계를 보여줍니다.
- 추가 정보의 효과는 실제 예측 시점의 정보 확보 가능성과 함께 해석해야 합니다.
- 비용 분석의 손실 회피액과 조사비는 가정에 따른 시나리오이며, 실제 운영 수익을 보장하지 않습니다.
- 변수 중요도와 범주별 사기 관련성은 인과관계를 의미하지 않습니다.
- 테스트를 이용한 사후 설명 분석은 모델 학습·설정 선택과 구분합니다.