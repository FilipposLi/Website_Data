test_data$converted <- ifelse(
  test_data$conversion_rate == 1, 1, 0
)
# Exploring different thersholds
train_prob <- predict(
  logistic_model,
  newdata = train_data,
  type = "response"
)
thresholds <- seq(0.1, 0.9, by = 0.05)

threshold_results <- data.frame()

for (t in thresholds) {
  
  predicted_class <- ifelse(train_prob >= t, 1, 0)
  
  cm <- table(
    Actual = factor(train_data$converted, levels = c(0, 1)),
    Predicted = factor(predicted_class, levels = c(0, 1))
  )
  
  sensitivity <- cm[2, 2] / sum(cm[2, ])
  specificity <- cm[1, 1] / sum(cm[1, ])
  
  balanced_accuracy <- (sensitivity + specificity) / 2
  
  threshold_results <- rbind(
    threshold_results,
    data.frame(
      Threshold = t,
      Sensitivity = sensitivity,
      Specificity = specificity,
      Balanced_Accuracy = balanced_accuracy
    )
  )
}
print(round(threshold_results, 3))

# Evaluate for thershold 0.85
# Apply the selected threshold to test predictions
predicted_prob <- predict(
  logistic_model,
  newdata = test_data,
  type = "response"
)

# Create confusion matrix
predicted_class_085 <- ifelse(
  predicted_prob >= 0.85, 1, 0
)
confusion_matrix_085 <- table(
  Actual = factor(test_data$converted, levels = c(0, 1)),
  Predicted = factor(predicted_class_085, levels = c(0, 1))
)

confusion_matrix_085

print(confusion_matrix_085)
cm <- confusion_matrix_085
sensitivity <- cm[2, 2] / sum(cm[2, ])
specificity <- cm[1, 1] / sum(cm[1, ])
accuracy <- sum(diag(cm)) / sum(cm)
balanced_accuracy <- (sensitivity + specificity) / 2
c(
  Accuracy = accuracy,
  Sensitivity = sensitivity,
  Specificity = specificity,
  Balanced_Accuracy = balanced_accuracy
)
