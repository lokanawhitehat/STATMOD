# EXERCISE 9(b)

# 1. INITIALIZATION
rm(list = ls())
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. LOAD DATA AND SPLIT
data(OJ)
set.seed(123)
train_indices <- sample(1:nrow(OJ), 800)
train_data <- OJ[train_indices, ]
test_data <- OJ[-train_indices, ]

# 3. FIT CLASSIFICATION TREE
oj_tree <- tree(Purchase ~ ., 
                data = train_data,
                control = tree.control(
                  nobs = nrow(train_data),
                  mincut = 5,
                  minsize = 10,
                  mindev = 0.01
                ))

# 4. GET TREE SUMMARY PROPERLY
tree_summary <- summary(oj_tree)

# 5. PRINT SUMMARY RESULTS
cat("--- Classification Tree Summary ---\n")
cat("Number of terminal nodes:", tree_summary$size, "\n")
cat("Residual mean deviance:", round(tree_summary$dev, 3), "\n")
cat("Misclassification error rate:", 
    round(tree_summary$misclass[1]/tree_summary$misclass[2], 4), "\n")
cat("Variables used in tree:\n")
print(names(which(tree_summary$used != 0)))

# 6. TRAINING ERROR
train_pred <- predict(oj_tree, type = "class")
train_error <- mean(train_pred != train_data$Purchase)
cat("\nTraining error rate:", round(train_error, 4), "\n")

# 7. VISUALIZE TREE
par(mar = c(2, 4, 3, 1))
plot(oj_tree,
     main = "OJ Purchase Classification Tree",
     sub = paste("Training Error:", round(train_error, 3)))
text(oj_tree,
     cex = 0.7,
     pretty = 0,
     xpd = TRUE)

# 8. TEST ERROR 
test_pred <- predict(oj_tree, test_data, type = "class")
test_error <- mean(test_pred != test_data$Purchase)
cat("Test error rate:", round(test_error, 4), "\n")

