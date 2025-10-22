# 9(j)

# 1. LOAD REQUIRED PACKAGES AND DATA
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. RECREATE TREES 
if (!exists("oj_tree") || !exists("pruned_tree")) {
  data(OJ)
  set.seed(123)
  train_indices <- sample(1:nrow(OJ), 800)
  train_data <- OJ[train_indices, ]
  
  # Build original tree
  oj_tree <- tree(Purchase ~ ., data = train_data)
  
  # Perform cross-validation and prune (from 9h)
  cv_results <- cv.tree(oj_tree, FUN = prune.misclass, K = 10)
  optimal_size <- cv_results$size[which.min(cv_results$dev)]
  pruned_tree <- prune.misclass(oj_tree, best = optimal_size)
}

# 3. CALCULATE TRAINING ERROR RATES
# Original tree
train_pred_original <- predict(oj_tree, type = "class")
train_error_original <- mean(train_pred_original != train_data$Purchase)

# Pruned tree
train_pred_pruned <- predict(pruned_tree, type = "class")
train_error_pruned <- mean(train_pred_pruned != train_data$Purchase)

# 4. COMPARE RESULTS
cat("=== TRAINING ERROR COMPARISON ===\n")
cat("Original tree (", sum(oj_tree$frame$var == "<leaf>"), "nodes): ", 
    round(train_error_original, 4), "\n", sep = "")
cat("Pruned tree (", sum(pruned_tree$frame$var == "<leaf>"), "nodes):   ", 
    round(train_error_pruned, 4), "\n", sep = "")
cat("Difference: ", round(train_error_pruned - train_error_original, 4), "\n")

# 5. VISUALIZE BOTH TREES
par(mfrow = c(1,2), mar = c(2,2,4,1))

# Original tree
plot(oj_tree, main = paste("Original Tree\n(", 
                           sum(oj_tree$frame$var == "<leaf>"), "nodes)"))
text(oj_tree, pretty = 0, cex = 0.7)
mtext(paste("Train Error:", round(train_error_original, 4)), 
      side = 1, line = 0.5, cex = 0.8)

# Pruned tree
plot(pruned_tree, main = paste("Pruned Tree\n(", 
                               sum(pruned_tree$frame$var == "<leaf>"), "nodes)"))
text(pruned_tree, pretty = 0, cex = 0.7)
mtext(paste("Train Error:", round(train_error_pruned, 4)), 
      side = 1, line = 0.5, cex = 0.8)

# 6. PERFORM STATISTICAL TEST (McNemar's test for paired comparisons)
if (!require(exact2x2)) install.packages("exact2x2")
library(exact2x2)

# Create contingency table of predictions
both_pred <- data.frame(
  Original = train_pred_original,
  Pruned = train_pred_pruned,
  Actual = train_data$Purchase
)

correct_original <- both_pred$Original == both_pred$Actual
correct_pruned <- both_pred$Pruned == both_pred$Actual

mcnemar_table <- table(Original = correct_original, Pruned = correct_pruned)
cat("\n=== McNEMAR'S TEST ===\n")
print(mcnemar.test(mcnemar_table))

# 7. SAVE RESULTS 
results <- data.frame(
  Tree = c("Original", "Pruned"),
  Nodes = c(sum(oj_tree$frame$var == "<leaf>"), 
            sum(pruned_tree$frame$var == "<leaf>")),
  TrainError = c(train_error_original, train_error_pruned)
)

write.csv(results, "train_error_comparison.csv", row.names = FALSE)

png("tree_comparison.png", width = 1000, height = 500)
par(mfrow = c(1,2))
plot(oj_tree, main = "Original Tree"); text(oj_tree, cex = 0.7)
plot(pruned_tree, main = "Pruned Tree"); text(pruned_tree, cex = 0.7)
dev.off()