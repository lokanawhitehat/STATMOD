# 9(e)

# 1. LOAD REQUIRED PACKAGES AND DATA
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. RECREATE TRAIN/TEST SPLIT AND TREE 
if (!exists("oj_tree") || !exists("test_data")) {
  data(OJ)
  set.seed(123)
  train_indices <- sample(1:nrow(OJ), 800)
  train_data <- OJ[train_indices, ]
  test_data <- OJ[-train_indices, ]
  oj_tree <- tree(Purchase ~ ., data = train_data)
}

# 3. MAKE PREDICTIONS ON TEST SET
test_predictions <- predict(oj_tree, newdata = test_data, type = "class")

# 4. CREATE CONFUSION MATRIX
confusion_matrix <- table(Predicted = test_predictions, Actual = test_data$Purchase)
cat("=== CONFUSION MATRIX ===\n")
print(confusion_matrix)

# 5. CALCULATE TEST ERROR RATE
test_error <- mean(test_predictions != test_data$Purchase)
cat("\nTest Error Rate:", round(test_error, 4), "\n")

# 6. COMPARE WITH TRAINING ERROR
train_predictions <- predict(oj_tree, type = "class")
train_error <- mean(train_predictions != train_data$Purchase)
cat("Training Error Rate:", round(train_error, 4), "\n")

# 7. CLASS-SPECIFIC ACCURACY METRICS
if (ncol(confusion_matrix) == 2) {  # Only if both classes present
  sensitivity <- confusion_matrix[1,1]/sum(confusion_matrix[,1])
  specificity <- confusion_matrix[2,2]/sum(confusion_matrix[,2])
  cat("\nClass-specific Metrics:\n")
  cat(" - CH Sensitivity (True Positive Rate):", round(sensitivity, 4), "\n")
  cat(" - MM Specificity (True Negative Rate):", round(specificity, 4), "\n")
}

# 8. VISUALIZE TEST PERFORMANCE
par(mfrow = c(1,2))
plot(oj_tree, main = "OJ Classification Tree")
text(oj_tree, pretty = 0, cex = 0.8)

# Confusion matrix visualization
if (exists("confusion_matrix")) {
  mosaicplot(confusion_matrix, 
             main = "Confusion Matrix",
             color = c("lightblue", "pink"),
             shade = TRUE)
}

# 9. SAVE RESULTS
write.csv(confusion_matrix, "oj_confusion_matrix.csv")
sink("oj_tree_results.txt")
cat("=== OJ TREE CLASSIFIER RESULTS ===\n\n")
cat("Test Error Rate:", test_error, "\n")
cat("Training Error Rate:", train_error, "\n")
if (exists("sensitivity")) {
  cat("\nSensitivity (CH):", sensitivity, "\n")
  cat("Specificity (MM):", specificity, "\n")
}
sink()