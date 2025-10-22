# 9(d)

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

# 3. SIMPLIFIED TREE PLOT FUNCTION
plot_oj_tree <- function(tree) {
  # Set up plot area
  par(mar = c(1, 1, 4, 1))
  
  # Create main plot
  plot(tree,
       main = "OJ Purchase Decision Tree",
       sub = "Terminal nodes show predicted class")
  
  # Add text labels (simplified version)
  text(tree, pretty = 0, cex = 0.8)
  
  # Add observation counts separately
  terminal_nodes <- which(tree$frame$var == "<leaf>")
  for(i in seq_along(terminal_nodes)) {
    node <- terminal_nodes[i]
    x <- 0.1 + 0.8 * (i-1)/(length(terminal_nodes)-1) # Spread along bottom
    text(x, 0.02, 
         paste("Node", rownames(tree$frame)[node], 
               ": n =", tree$frame$n[node]),
         cex = 0.7, col = "blue")
  }
}

# 4. GENERATE THE PLOT
plot_oj_tree(oj_tree)

# 5. VARIABLE IMPORTANCE CALCULATION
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

# 6. TREE INTERPRETATION
cat("\n=== TREE INTERPRETATION ===\n")
cat("Key Splits:\n")
cat("1. First split: LoyalCH <", oj_tree$frame$splits[1, "cutleft"], "\n")
cat("   - Left branch: Predicts MM for less loyal customers\n")
cat("   - Right branch: Predicts CH for loyal customers\n\n")

cat("2. Secondary Splits:\n")
cat("   - PriceDiff: Thresholds at", 
    unique(oj_tree$frame$splits[grep("PriceDiff", rownames(oj_tree$frame)), "cutleft"]), "\n")
cat("   - SpecialCH: Affects promotional purchases\n\n")

cat("Variable Importance (by split count):\n")
print(var_importance)

# 7. SAVE PLOT 
png("oj_tree_plot.png", width = 1000, height = 700)
plot(oj_tree, main = "OJ Purchase Decision Tree")
text(oj_tree, pretty = 0, cex = 0.8)
dev.off()