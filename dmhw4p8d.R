# 8(d) - BAGGING

# 1. INITIAL SETUP
rm(list = ls())  # Clear workspace
if (!require(randomForest)) install.packages("randomForest")
if (!require(ISLR)) install.packages("ISLR")
library(randomForest)
library(ISLR)

# 2. DATA PREPARATION
data(Carseats)
set.seed(123)  # For reproducibility
train_indices <- sample(1:nrow(Carseats), nrow(Carseats)/2)

# 3. BAGGING IMPLEMENTATION
# Note: Bagging is Random Forest with mtry = all predictors (p)
bag_model <- randomForest(Sales ~ .,
                          data = Carseats,
                          subset = train_indices,
                          mtry = ncol(Carseats) - 1,  # Use all 10 predictors
                          ntree = 500,               # Number of trees
                          importance = TRUE,         # Track variable importance
                          do.trace = 100)            # Print progress every 100 trees

# 4. TEST SET PREDICTION
test_data <- Carseats[-train_indices,]
bag_pred <- predict(bag_model, newdata = test_data)
test_mse <- mean((bag_pred - test_data$Sales)^2)

# 5. VARIABLE IMPORTANCE ANALYSIS
importance_measures <- importance(bag_model)
varImpPlot(bag_model,
           main = "Variable Importance in Bagging Model",
           pch = 19,
           col = "blue")

# 6. RESULTS SUMMARY
cat("--- Bagging Results ---\n")
cat("Test MSE:", round(test_mse, 3), "\n")
cat("\nVariable Importance (Higher = More Important):\n")
print(importance_measures[order(-importance_measures[, "%IncMSE"]), ])

# 7. VISUALIZATION
# Plot error vs number of trees
plot(bag_model, 
     main = "Bagging Error vs Number of Trees",
     lwd = 2)
legend("topright", 
       legend = c("OOB Error", "Test MSE"),
       col = c("black", "red"),
       lty = 1)

# Add test MSE reference line
abline(h = test_mse, col = "red", lty = 2)

# 8. SAVE OUTPUT 
png("bagging_results.png", width = 1200, height = 800)
par(mfrow = c(1,2))
varImpPlot(bag_model)
plot(bag_model)
abline(h = test_mse, col = "red", lty = 2)
dev.off()