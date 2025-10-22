# 9(g) - WITH VISIBLE PLOTS

# 1. LOAD PACKAGES AND DATA
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. SET UP DATA AND TREE 
if (!exists("oj_tree") || !exists("cv_results")) {
  data(OJ)
  set.seed(123)
  train <- sample(1:nrow(OJ), 800)
  oj_tree <- tree(Purchase ~ ., data = OJ, subset = train)
  
  # Cross-validation
  cv_results <- cv.tree(oj_tree, FUN = prune.misclass, K = 10)
}

# 3. CREATE PLOT WITH GUARANTEED VISIBILITY
# First check if you're using RStudio
if (Sys.getenv("RSTUDIO") == "1") {
  # For RStudio, open a new plot window
  x11(width = 10, height = 6)
} else {
  # For other environments, ensure graphics device is open
  dev.new(width = 10, height = 6)
}

# Set larger margins and font sizes
par(mar = c(5, 5, 4, 2) + 0.1, cex.lab = 1.3, cex.main = 1.5)

# Create the plot with enhanced visibility
plot(cv_results$size, cv_results$dev,
     type = "b",        # Both points and lines
     pch = 19,         # Solid circles
     col = "dodgerblue3",
     lwd = 2,          # Thicker lines
     cex = 1.5,        # Larger points
     xlab = "Number of Terminal Nodes",
     ylab = "Cross-Validated Classification Error Rate",
     main = "Optimal Tree Size Selection\n(From 10-Fold Cross-Validation)")

# Highlight optimal point with red
optimal_size <- cv_results$size[which.min(cv_results$dev)]
points(optimal_size, min(cv_results$dev), 
       pch = 8,        # Star symbol
       col = "red", 
       cex = 2, 
       lwd = 2)
abline(v = optimal_size, col = "red", lty = 2, lwd = 2)

# Add informative text
text(optimal_size, min(cv_results$dev), 
     labels = paste("Optimal:", optimal_size, "nodes"),
     pos = 4,          # Position text to the right
     col = "red", 
     cex = 1.2)

# Add grid for better readability
grid(col = "gray80")

# 4. PRINT RESULTS
cat("=== CROSS-VALIDATION RESULTS ===\n")
results <- data.frame(
  Nodes = cv_results$size,
  Error = round(cv_results$dev, 4)
)
print(results)

cat("\nOptimal tree size:", optimal_size, "nodes\n")
cat("Minimum error:", round(min(cv_results$dev), 4), "\n")

# 5. SAVE PLOT 
png("tree_size_vs_error.png", width = 1000, height = 600)
par(mar = c(5, 5, 4, 2) + 0.1, cex.lab = 1.3, cex.main = 1.5)
plot(cv_results$size, cv_results$dev, type = "b", pch = 19, col = "dodgerblue3",
     xlab = "Number of Terminal Nodes", ylab = "Cross-Validated Error Rate",
     main = "Optimal Tree Size Selection")
points(optimal_size, min(cv_results$dev), pch = 8, col = "red", cex = 2)
dev.off()