# 9(f)

# 1. LOAD REQUIRED PACKAGES
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. LOAD DATA AND CREATE TREE 
if (!exists("oj_tree")) {
  data(OJ)
  set.seed(123)
  train_indices <- sample(1:nrow(OJ), 800)
  train_data <- OJ[train_indices, ]
  test_data <- OJ[-train_indices, ]
  oj_tree <- tree(Purchase ~ ., data = train_data)
}

# 3. CROSS-VALIDATION FOR TREE PRUNING
set.seed(123)  # For reproducible results
cv_results <- cv.tree(
  oj_tree,
  FUN = prune.misclass,
  K = 10  # 10-fold cross-validation
)

# 4. PLOT CV RESULTS
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2) + 0.1)

# Plot 1: Size vs Error
plot(cv_results$size, cv_results$dev,
     type = "b", pch = 19, col = "blue",
     xlab = "Number of Terminal Nodes",
     ylab = "Misclassification Error",
     main = "CV Error vs Tree Size")

optimal_size <- cv_results$size[which.min(cv_results$dev)]
abline(v = optimal_size, col = "red", lty = 2)
text(optimal_size + 0.5, min(cv_results$dev) + 0.01,
     paste("Optimal:", optimal_size), pos = 4, col = "red")

# Plot 2: k vs Error
plot(cv_results$k, cv_results$dev,
     type = "b", pch = 19, col = "darkgreen",
     xlab = "Complexity Parameter (k)",
     ylab = "Misclassification Error",
     main = "CV Error vs Complexity")

# 5. PRUNE TREE TO OPTIMAL SIZE
pruned_tree <- prune.misclass(oj_tree, best = optimal_size)

# 6. COMPARE PERFORMANCE
cat("=== TREE COMPARISON ===\n")
cat("Original tree size:", sum(oj_tree$frame$var == "<leaf>"), "nodes\n")
cat("Pruned tree size:", optimal_size, "nodes\n\n")

# Test error comparison
original_pred <- predict(oj_tree, test_data, type = "class")
original_error <- mean(original_pred != test_data$Purchase)

pruned_pred <- predict(pruned_tree, test_data, type = "class")
pruned_error <- mean(pruned_pred != test_data$Purchase)

cat("=== TEST ERROR RATES ===\n")
cat("Original tree:", round(original_error, 4), "\n")
cat("Pruned tree:", round(pruned_error, 4), "\n")

# 7. VISUALIZE PRUNED TREE
par(mfrow = c(1, 1))
plot(pruned_tree, main = paste("Pruned Tree (", optimal_size, "Nodes)", sep = ""))
text(pruned_tree, pretty = 0, cex = 0.8)

# 8. SAVE RESULTS 
png("tree_cv_results.png", width = 1000, height = 500)
par(mfrow = c(1, 2))
plot(cv_results$size, cv_results$dev, 
     type = "b", pch = 19, col = "blue",
     xlab = "Number of Terminal Nodes", 
     ylab = "Misclassification Error")
plot(pruned_tree, main = "Pruned Classification Tree")
text(pruned_tree, pretty = 0, cex = 0.8)
dev.off()