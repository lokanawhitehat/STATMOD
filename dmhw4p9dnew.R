# 1. LOAD REQUIRED PACKAGES
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. BUILD OR LOAD TREE MODEL
if (!exists("oj_tree")) {
  data(OJ)
  set.seed(123)
  train_indices <- sample(1:nrow(OJ), 800)
  train_data <- OJ[train_indices, ]
  oj_tree <- tree(Purchase ~ ., data = train_data)
}

# 3. PLOT THE TREE (using dev.new() to force new window)
dev.new() # Open a new graphics device
par(mar = c(2, 2, 4, 2)) # Reasonable margins
plot(oj_tree, main = "OJ Purchase Decision Tree")
text(oj_tree, pretty = 0, cex = 0.8)

# 4. VARIABLE IMPORTANCE
get_var_importance <- function(tree) {
  split_vars <- tree$frame$var[tree$frame$var != "<leaf>"]
  var_counts <- table(split_vars)
  importance_df <- data.frame(
    Variable = names(var_counts),
    SplitCount = as.numeric(var_counts),
    stringsAsFactors = FALSE
  )
  importance_df[order(-importance_df$SplitCount), ]
}

var_importance <- get_var_importance(oj_tree)

# 5. TREE INTERPRETATION
cat("\n=== TREE INTERPRETATION ===\n")
cat("Key Splits:\n")
cat("1. First split: LoyalCH <", oj_tree$frame$splits[1, "cutleft"], "\n")
cat("   - Left branch: Predicts MM for less loyal customers\n")
cat("   - Right branch: Predicts CH for loyal customers\n\n")

cat("2. Secondary Splits:\n")
price_diff_splits <- unique(oj_tree$frame$splits[grep("PriceDiff", rownames(oj_tree$frame)), "cutleft"])
cat("   - PriceDiff: Thresholds at", if(length(price_diff_splits)>0) price_diff_splits else "none", "\n")
cat("   - SpecialCH: Affects promotional purchases\n\n")

cat("Variable Importance (by split count):\n")
print(var_importance[var_importance$SplitCount > 0, ]) # Only show variables used in splits

# 6. SAVE PLOT 
png("oj_tree_plot.png", width = 1000, height = 700)
plot(oj_tree, main = "OJ Purchase Decision Tree")
text(oj_tree, pretty = 0, cex = 0.8)
dev.off()

# 7. VERIFYCATION
if(file.exists("oj_tree_plot.png")) {
  cat("\nPlot saved successfully as 'oj_tree_plot.png'\n")
} else {
  cat("\nFailed to save plot\n")
}