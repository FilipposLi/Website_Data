###   Logistic Regression   ###

train_data$converted <- ifelse(
  train_data$conversion_rate == 1, 1, 0
)
table(train_data$converted)
prop.table(table(train_data$converted)) * 100

logistic_model <- glm(
  converted ~ page_views + session_duration +
    bounce_rate + traffic_source +
    time_on_page + previous_visits,
  data = train_data,
  family = binomial(link = "logit")
)

summary(logistic_model)
# Calculate odds ratios
odds_ratios <- exp(coef(logistic_model))

# Calculate 95% confidence intervals
confidence_intervals <- exp(confint.default(logistic_model))

results <- data.frame(
  Odds_Ratio = odds_ratios,
  Lower_CI = confidence_intervals[, 1],
  Upper_CI = confidence_intervals[, 2]
)

round(results, 3)
# Pseudo R squared
mcfadden_r2 <- 1 -
  (deviance(logistic_model) /
     logistic_model$null.deviance)

mcfadden_r2

# Check multicollinearity
# install.packages("car")
library(car)
# Calculate VIF
vif(logistic_model)

# Evaluate Model performance
test_data$converted <- ifelse(
test_data$conversion_rate == 1, 1, 0
)
# Generate predicted probabilities
predicted_prob <- predict(
  logistic_model,
  newdata = test_data,
  type = "response"
)

# Clasify prdictions
predicted_class <- ifelse(predicted_prob >= 0.5, 1, 0)
# Compare with actual
confusion_matrix <- table(
  Actual = test_data$converted,
  Predicted = predicted_class
)
print(confusion_matrix) 
# Accurancy Measures
accuracy <- sum(diag(confusion_matrix)) /
  sum(confusion_matrix)
sensitivity <- 180 / (180 + 6)
specificity <- 2 / (2 + 12)
precision <- 180 / (180 + 12)
balanced_accuracy <- (sensitivity + specificity) / 2
c(
  Accuracy = accuracy,
  Sensitivity = sensitivity,
  Specificity = specificity,
  Precision = precision,
  Balanced_Accuracy = balanced_accuracy
)

# AUC curve
library(pROC)
roc_model <- roc(
  response = test_data$converted,
  predictor = predicted_prob
)

auc(roc_model)
ci.auc(roc_model)