#  8(c)

# 1. INITIALIZATION
rm(list = ls())  # Clear workspace
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. DATA PREPARATION
data(Carseats)
set.seed(123)  # Reproducible results
train_indices <- sample(1:nrow(Carseats), nrow(Carseats)/2)

# 3. BUILD FULL TREE
full_tree <- tree(Sales ~ .,
                  data = Carseats,
                  subset = train_indices,
                  control = tree.control(
                    nobs = length(train_indices),
                    mincut = 5,
                    minsize = 10,
                    mindev = 0.01
                  ))

# 4. CROSS-VALIDATION
cv_results <- cv.tree(full_tree, FUN = prune.tree, K = 10)

# 5. PLOT CV ERROR
dev.new(width = 8, height = 6)
par(mar = c(5,4,3,2))
plot(cv_results$size, cv_results$dev,
     type = "b", pch = 19, col = "blue",
     xlab = "Tree Size (Terminal Nodes)",
     ylab = "Cross-Validated MSE",
     main = "Optimal Tree Size Selection")

optimal_size <- cv_results$size[which.min(cv_results$dev)]
abline(v = optimal_size, col = "red", lty = 2)
legend("topright", 
       legend = paste("Optimal size:", optimal_size),
       col = "red", lty = 2)

# 6. PRUNE TREE
pruned_tree <- prune.tree(full_tree, best = optimal_size)

# 7. CALCULATE TEST ERRORS
full_pred <- predict(full_tree, Carseats[-train_indices,])
full_mse <- mean((full_pred - Carseats[-train_indices, "Sales"])^2)

pruned_pred <- predict(pruned_tree, Carseats[-train_indices,])
pruned_mse <- mean((pruned_pred - Carseats[-train_indices, "Sales"])^2)

# 8. RESULTS COMPARISON
results <- data.frame(
  Tree = c("Full", "Pruned"),
  Nodes = c(length(unique(full_tree$where)), optimal_size),
  Test_MSE = c(full_mse, pruned_mse)
)

print(results)

# 9. VISUALIZE PRUNED TREE
dev.new(width = 10, height = 7)
par(mar = c(3,3,3,1))
plot(pruned_tree,
     main = paste("Pruned Regression Tree (Size:", optimal_size, ")"),
     sub = paste("Test MSE:", round(pruned_mse, 3)))
text(pruned_tree, cex = 0.8, pretty = 0)

# 10. SAVE OUTPUT 
png("tree_pruning_results.png", width = 1000, height = 800)
par(mfrow = c(1,2))
plot(cv_results$size, cv_results$dev, type = "b", 
     main = "Cross-Validation Results")
plot(pruned_tree, main = "Pruned Tree")
text(pruned_tree, cex = 0.7)
dev.off()