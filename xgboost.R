# Load required libraries
library(data.table)
library(xgboost)
library(caret)

# Load the dataset
data <- fread("fake_real_jobs_200k.csv", stringsAsFactors = TRUE)

# Handle missing values (simple removal, adjust as needed)
data <- na.omit(data)

# Encode target variable (assuming column 'fraudulent' is 0 or 1)
data$fraudulent <- as.numeric(as.factor(data$fraudulent)) - 1

# Feature selection: remove non-numeric columns or use dummy variables
# Assuming 'fraudulent' is the target, and rest are predictors
features <- setdiff(names(data), "fraudulent")

# Convert to dummy variables for categorical features
dummies <- dummyVars(~ ., data = data[, ..features])
X <- predict(dummies, newdata = data[, ..features])

# Convert to matrix for XGBoost
X_matrix <- as.matrix(X)
y <- data$fraudulent

# Train-Test Split
set.seed(123)
train_index <- createDataPartition(y, p = 0.8, list = FALSE)
X_train <- X_matrix[train_index, ]
X_test <- X_matrix[-train_index, ]
y_train <- y[train_index]
y_test <- y[-train_index]

# Convert to xgb.DMatrix
dtrain <- xgb.DMatrix(data = X_train, label = y_train)
dtest <- xgb.DMatrix(data = X_test, label = y_test)

# Train the model
params <- list(
  objective = "binary:logistic",
  eval_metric = "auc",
  max_depth = 6,
  eta = 0.1
)

xgb_model <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 100,
  watchlist = list(train = dtrain, eval = dtest),
  early_stopping_rounds = 10,
  verbose = 0
)

# Save the model
saveRDS(xgb_model, "xgboost_model.rds")

# Optional: Print AUC
pred <- predict(xgb_model, dtest)
auc <- roc(y_test, pred)$auc
print(paste("Test AUC:", round(auc, 4)))
