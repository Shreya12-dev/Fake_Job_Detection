# Load required libraries
library(tidyverse)
library(randomForest)
library(caret)
library(pROC)


job_data <- read.csv("job_data_with_fraud_indicators.csv", stringsAsFactors = FALSE)

# Select features for the model
features <- c(
  # Description features
  "has_description", "suspicious_words_desc", "suspicious_length_desc", "poor_grammar_desc",
  
  # Company profile features
  "has_company_profile", "suspicious_company", "suspicious_length_company", "has_website",
  
  # Requirements features
  "has_requirements", "suspicious_requirements", "suspicious_length_req",
  
  # Location features
  "has_location", "multiple_locations", "vague_location",
  
  # Salary features
  "has_salary", "unrealistic_salary"
)

# Prepare the data
model_data <- job_data %>%
  select(all_of(features), is_fraudulent) %>%
  mutate(is_fraudulent = as.factor(is_fraudulent))

# Split the data into training and testing sets (70% training, 30% testing)
set.seed(123)  # For reproducibility
train_index <- createDataPartition(model_data$is_fraudulent, p = 0.7, list = FALSE)
train_data <- model_data[train_index, ]
test_data <- model_data[-train_index, ]

# Train the Random Forest model
rf_model <- randomForest(
  is_fraudulent ~ .,
  data = train_data,
  ntree = 500,           # Number of trees
  mtry = sqrt(length(features)),  # Number of features to consider at each split
  importance = TRUE,     # Calculate variable importance
  do.trace = 100        # Print progress every 100 trees
)

# Make predictions on test data
predictions <- predict(rf_model, test_data, type = "prob")
predicted_classes <- ifelse(predictions[, 2] > 0.5, 1, 0)

# Evaluate the model
confusion_matrix <- confusionMatrix(
  factor(predicted_classes, levels = c("0", "1")),
  test_data$is_fraudulent
)

# Calculate ROC curve and AUC
roc_curve <- roc(test_data$is_fraudulent, predictions[, 2])
auc_score <- auc(roc_curve)

# Print model evaluation
cat("\nModel Evaluation:\n")
print(confusion_matrix)
cat("\nAUC Score:", auc_score, "\n")

# Plot ROC curve
plot(roc_curve, main = "ROC Curve for Fraud Detection Model")

# Variable Importance
importance_df <- as.data.frame(importance(rf_model))
importance_df$Feature <- rownames(importance_df)
importance_df <- importance_df %>%
  arrange(desc(MeanDecreaseGini))

# Plot variable importance
ggplot(importance_df, aes(x = reorder(Feature, MeanDecreaseGini), y = MeanDecreaseGini)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Variable Importance in Fraud Detection",
       x = "Feature",
       y = "Mean Decrease in Gini") +
  theme_minimal()

saveRDS(rf_model, "fraud_detection_model.rds")

# Print top important features
cat("\nTop 10 Most Important Features:\n")
print(head(importance_df, 10)) 