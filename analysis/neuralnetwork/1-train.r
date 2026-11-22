# load packages
if (!requireNamespace("neuralnet", quietly = TRUE)) {
  install.packages("neuralnet")
}
library(neuralnet)

if (!requireNamespace("caret", quietly = TRUE)) {
  install.packages("caret")
}
library(caret)

# call source file
p <- readRDS("src/processed/preprocessed_claims.rds")

# create train/valid data
x_train <- as.data.frame(p$basic$train$x_nn)
x_valid <- as.data.frame(p$basic$valid$x_nn)

y_train <- p$basic$train$y_numeric
y_valid <- p$basic$valid$y_numeric

names(x_train) <- make.names(names(x_train), unique = TRUE)
names(x_valid) <- make.names(names(x_valid), unique = TRUE)

# check 
print(dim(x_train))
print(dim(x_valid))

# create train data and formula
train_nn <- data.frame(
  x_train,
  FraudFound_P = y_train
)

nn_formula <- reformulate(
  termlabels = names(x_train),
  response = "FraudFound_P"
)

# nn ML
set.seed(99)

nn_basic <- neuralnet(
  formula = nn_formula,
  data = train_nn,
  hidden = 3,
  act.fct = "logistic",
  linear.output = FALSE,
  err.fct = "ce",
  stepmax = 1e6
)

# check convergence
if (is.null(nn_basic$result.matrix)) {
  stop("학습이 수렴하지 않았습니다. 경고 메시지를 확인하세요.")
}

nn_basic$result.matrix
