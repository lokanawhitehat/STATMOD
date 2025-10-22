# COMPLETE SOLUTION FOR EXERCISE 9(i)

# 1. LOAD REQUIRED PACKAGES AND DATA
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. RECREATE TREE AND CV RESULTS (if not already in environment)
if (!exists("oj_tree") || !exists("cv_results")) {
  data(OJ)
  set.seed(123)
  train_indices <- sample(1:nrow(OJ), 800)
  train_data <- OJ[train_indices, ]
  test_data <- OJ[-train_indices, ]
  
  # Build original tree
  oj_tree <- tree(Purchase ~ ., data = train_data)
  
  # Perform 10-fold cross-validation
  cv_results <- cv.tree(
    oj_tree,
    FUN = prune.misclass,
    K = 10
  )
}

# 3. FIND OPTIMAL TREE SIZE (from 9h)
optimal_size <- cv_results$size[which.min(cv_results$dev)]

# 4. CREATE PRUNED TREE
pruned_tree <- prune.misclass(oj_tree, best = optimal_size)

# 5. VISUALIZE THE PRUNED TREE
par(mfrow = c(1,1), mar = c(2,2,4,2))
plot(pruned_tree,
     main = paste("Pruned Tree (", optimal_size, "Terminal Nodes)", sep = ""))
text(pruned_tree, pretty = 0, cex = 0.8)

# 6. SHOW TREE STRUCTURE
cat("\n=== PRUNED TREE STRUCTURE ===\n")
print(pruned_tree)

# 7. COMPARE NODE COUNTS
cat("\n=== TREE SIZE COMPARISON ===\n")
cat("Original tree:", sum(oj_tree$frame$var == "<leaf>"), "terminal nodes\n")
cat("Pruned tree:", sum(pruned_tree$frame$var == "<leaf>"), "terminal nodes\n")

# 8. SAVE PRUNED TREE (Optional)
save(pruned_tree, file = "oj_pruned_tree.RData")

# 9. SAVE TREE PLOT (Optional)
png("pruned_tree_plot.png", width = 800, height = 600, res = 120)
plot(pruned_tree, main = paste("Pruned Tree (", optimal_size, "Nodes)"))
text(pruned_tree, pretty = 0, cex = 0.8)
dev.off()

# 10. OUTPUT SUMMARY
sink("pruned_tree_summary.txt")
cat("=== PRUNED TREE SUMMARY ===\n")
cat("Optimal size:", optimal_size, "nodes\n")
cat("Terminal nodes:", sum(pruned_tree$frame$var == "<leaf>"), "\n\n")
cat("Tree structure:\n")
print(pruned_tree)
sink()