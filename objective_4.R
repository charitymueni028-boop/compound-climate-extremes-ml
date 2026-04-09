# Objective 4: XGBoost Rare Event Prediction

library(dplyr)
library(xgboost)
library(caret)
library(VineCopula)

data_xgb_all <- seasonal_extremes %>%
  filter(!is.na(min_prec) & !is.na(max_temp)) %>%
  mutate(
    joint_extreme = ifelse(min_prec <= quantile(min_prec,0.10) &
                           max_temp >= quantile(max_temp,0.90),1,0)
  )

predictors <- c("min_prec","max_temp")
response <- "joint_extreme"

set.seed(123)
train_index <- createDataPartition(data_xgb_all[[response]], p=0.8, list=FALSE)

train_data <- data_xgb_all[train_index,]
test_data  <- data_xgb_all[-train_index,]

X_train <- as.matrix(train_data[,predictors])
X_test  <- as.matrix(test_data[,predictors])

dtrain <- xgb.DMatrix(X_train, label=train_data[[response]])
dtest  <- xgb.DMatrix(X_test, label=test_data[[response]])

params <- list(objective="binary:logistic", eval_metric="auc")

model <- xgb.train(params=params, data=dtrain, nrounds=50)

pred <- predict(model, X_test)
print(pred)
