#EXERCISE 9(k)

# 1. LOAD REQUIRED PACKAGES AND DATA
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. RECREATE TREES AND TEST SET (if not already in environment)
if (!exists("oj_tree") || !exists("pruned_tree") || !exists("test_data")) {
  data(OJ)
  set.seed(123)
  train_indices <- sample(1:nrow(OJ), 800)
  train_data <- OJ[train_indices, ]
  test_data <- OJ[-train_indices, ]
  
  # Build original tree
  oj_tree <- tree(Purchase ~ ., data = train_data)
  
  # Perform cross-validation and prune (from 9h)
  cv_results <- cv.tree(oj_tree, FUN = prune.misclass, K = 10)
  optimal_size <- cv_results$size[which.min(cv_results$dev)]
  pruned_tree <- prune.misclass(oj_tree, best = optimal_size)
}

# 3. CALCULATE TEST ERROR RATES
# Original tree predictions
test_pred_original <- predict(oj_tree, newdata = test_data, type = "class")
test_error_original <- mean(test_pred_original != test_data$Purchase)

# Pruned tree predictions
test_pred_pruned <- predict(pruned_tree, newdata = test_data, type = "class")
test_error_pruned <- mean(test_pred_pruned != test_data$Purchase)

# 4. COMPARE RESULTS
cat("=== TEST ERROR COMPARISON ===\n")
cat("Original tree (", sum(oj_tree$frame$var == "<leaf>"), "nodes): ", 
    round(test_error_original, 4), "\n", sep = "")
cat("Pruned tree (", sum(pruned_tree$frame$var == "<leaf>"), "nodes):   ", 
    round(test_error_pruned, 4), "\n", sep = "")
cat("Difference: ", round(test_error_pruned - test_error_original, 4), "\n")

# 5. CONFUSION MATRICES
cat("\n=== CONFUSION MATRICES ===\n")
cat("Original Tree:\n")
print(table(Predicted = test_pred_original, Actual = test_data$Purchase))
cat("\nPruned Tree:\n")
print(table(Predicted = test_pred_pruned, Actual = test_data$Purchase))

# 6. STATISTICAL SIGNIFICANCE TEST (McNemar)
if (!require(exact2x2)) install.packages("exact2x2")
library(exact2x2)

# Create paired comparison table
both_correct <- data.frame(
  Original = test_pred_original == test_data$Purchase,
  Pruned = test_pred_pruned == test_data$Purchase
)
mcnemar_table <- table(both_correct)
cat("\n=== McNEMAR'S TEST ===\n")
print(mcnemar.test(mcnemar_table))

# 7. VISUAL COMPARISON
par(mfrow = c(1,2), mar = c(3,3,4,1))

# Original tree performance
plot(oj_tree, main = paste("Original Tree\nTest Error:", round(test_error_original, 4)))
text(oj_tree, cex = 0.7)

# Pruned tree performance
plot(pruned_tree, main = paste("Pruned Tree\nTest Error:", round(test_error_pruned, 4)))
text(pruned_tree, cex = 0.7)

# 8. SAVE RESULTS 
results <- data.frame(
  Tree = c("Original", "Pruned"),
  Nodes = c(sum(oj_tree$frame$var == "<leaf>"), sum(pruned_tree$frame$var == "<leaf>")),
  TestError = c(test_error_original, test_error_pruned)
)
write.csv(results, "test_error_comparison.csv", row.names = FALSE)

# 9. FINAL INTERPRETATION
cat("\n=== INTERPRETATION ===\n")
if (test_error_pruned < test_error_original) {
  cat("The pruned tree performs better on test data (lower error rate).\n")
} else if (test_error_pruned > test_error_original) {
  cat("The original tree performs better on test data (lower error rate).\n")
} else {
  cat("Both trees perform equally on test data.\n")
}
cat("McNemar's test indicates whether this difference is statistically significant.\n")