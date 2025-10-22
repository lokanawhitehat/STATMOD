# 8(e) - RANDOM FOREST

# 1. INITIALIZATION AND DATA LOADING
rm(list = ls())  # Clear workspace
if (!require(randomForest)) install.packages("randomForest")
if (!require(ISLR)) install.packages("ISLR")
library(randomForest)
library(ISLR)

# Load and prepare data
data(Carseats)
set.seed(123)  # For reproducibility
train_indices <- sample(1:nrow(Carseats), nrow(Carseats)/2)
train_data <- Carseats[train_indices, ]
test_data <- Carseats[-train_indices, ]

# 2. RANDOM FOREST IMPLEMENTATION
rf_model <- randomForest(Sales ~ .,
                         data = train_data,
                         ntree = 500,        # Number of trees
                         mtry = 3,           # Default p/3 for regression
                         importance = TRUE,  # Track variable importance
                         do.trace = 50)      # Print progress every 50 trees

# 3. MODEL EVALUATION
# Test set predictions
rf_pred <- predict(rf_model, newdata = test_data)
test_mse <- mean((rf_pred - test_data$Sales)^2)

# 4. VARIABLE IMPORTANCE ANALYSIS
importance_measures <- importance(rf_model)
varImpPlot(rf_model,
           main = "Random Forest Variable Importance",
           pch = 19,
           col = "blue")

# 5. EFFECT OF mtry PARAMETER
# Test different mtry values (1 to p)
p <- ncol(train_data) - 1  # Number of predictors
mtry_values <- 1:p
mtry_results <- sapply(mtry_values, function(m) {
  model <- randomForest(Sales ~ .,
                        data = train_data,
                        mtry = m,
                        ntree = 200)  # Fewer trees for quick evaluation
  pred <- predict(model, newdata = test_data)
  mean((pred - test_data$Sales)^2)
})

# Plot mtry vs MSE
plot(mtry_values, mtry_results,
     type = "b", pch = 19, col = "blue",
     xlab = "mtry (Number of Variables at Split)",
     ylab = "Test MSE",
     main = "Effect of mtry on Random Forest Performance")
abline(v = which.min(mtry_results), lty = 2, col = "red")
points(which.min(mtry_results), min(mtry_results), pch = 8, col = "red", cex = 2)
text(which.min(mtry_results), min(mtry_results),
     labels = paste("Optimal mtry =", which.min(mtry_results)),
     pos = 4, col = "red")

# 6. RESULTS SUMMARY
cat("--- Random Forest Results ---\n")
cat("Test MSE:", round(test_mse, 3), "\n")
cat("Optimal mtry:", which.min(mtry_results), "\n")
cat("\nVariable Importance:\n")
print(importance_measures[order(-importance_measures[, "%IncMSE"]), ])

# 7. SAVE OUTPUT 
png("random_forest_results.png", width = 1200, height = 800)
par(mfrow = c(1, 2))
varImpPlot(rf_model)
plot(mtry_values, mtry_results, type = "b")
abline(v = which.min(mtry_results), lty = 2, col = "red")
dev.off()