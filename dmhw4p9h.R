# 9(h)

# 1. LOAD REQUIRED PACKAGES
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. LOAD DATA AND BUILD TREE 
if (!exists("oj_tree") || !exists("cv_results")) {
  data(OJ)
  set.seed(123)
  train <- sample(1:nrow(OJ), 800)
  test <- setdiff(1:nrow(OJ), train)
  
  # Build tree
  oj_tree <- tree(Purchase ~ ., data = OJ, subset = train)
  
  # Cross-validation
  cv_results <- cv.tree(oj_tree, FUN = prune.misclass, K = 10)
}

# 3. FIND OPTIMAL TREE SIZE
optimal_size <- cv_results$size[which.min(cv_results$dev)]
min_error <- min(cv_results$dev)

# 4. PRINT RESULTS CLEARLY
cat("=== CROSS-VALIDATION RESULTS ===\n")
cv_table <- data.frame(
  Nodes = cv_results$size,
  Error_Rate = round(cv_results$dev, 4)
)
print(cv_table)  # Now prints without row.names error

cat("\n=== OPTIMAL TREE ===\n")
cat("Size (terminal nodes):", optimal_size, "\n")
cat("Minimum error rate:", min_error, "\n")

# 5. VISUALIZATION
par(mar = c(5,4,4,2))
plot(cv_results$size, cv_results$dev,
     type = "b", pch = 19, col = "blue",
     xlab = "Number of Terminal Nodes",
     ylab = "Misclassification Rate",
     main = "Optimal Tree Size Selection")

# Highlight optimal point
points(optimal_size, min_error, pch = 8, col = "red", cex = 2)
abline(v = optimal_size, col = "red", lty = 2)
text(optimal_size + 0.5, min_error + 0.01,
     paste("Optimal:", optimal_size, "nodes"), pos = 4, col = "red")

# 6. PRUNE TREE 
pruned_tree <- prune.misclass(oj_tree, best = optimal_size)

# 7. SAVE RESULTS 
write.csv(cv_table, "cv_results.csv", row.names = FALSE)
png("optimal_tree_plot.png", width = 800, height = 600)
plot(cv_results$size, cv_results$dev, type = "b", pch = 19, col = "blue",
     xlab = "Number of Terminal Nodes", ylab = "Misclassification Rate")
dev.off()