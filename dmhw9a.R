# 8(f) - BART ANALYSIS

# 1. INITIAL SETUP AND DATA PREPARATION
rm(list = ls())  # Clear workspace
if (!require(BART)) install.packages("BART")
if (!require(ISLR)) install.packages("ISLR")
library(BART)
library(ISLR)

# Load and prepare data
data(Carseats)
set.seed(123)  # For reproducibility

# Create train/test split (consistent with previous parts)
train_indices <- sample(1:nrow(Carseats), nrow(Carseats)/2)
train_data <- Carseats[train_indices, ]
test_data <- Carseats[-train_indices, ]

# 2. PREPARE DATA MATRICES FOR BART
# Convert factors to numeric (BART requires numeric matrices)
x_train <- model.matrix(Sales ~ . - 1, data = train_data)
x_test <- model.matrix(Sales ~ . - 1, data = test_data)
y_train <- train_data$Sales

# 3. RUN BART MODEL
bart_fit <- gbart(x.train = x_train, 
                  y.train = y_train,
                  x.test = x_test,
                  ntree = 200,           # Number of trees
                  nskip = 100,           # Burn-in iterations
                  ndpost = 1000)         # Posterior samples

# 4. MODEL EVALUATION
# Test set predictions
bart_pred <- bart_fit$yhat.test.mean
test_mse <- mean((bart_pred - test_data$Sales)^2)

# 5. VARIABLE IMPORTANCE
# Get variable inclusion proportions
var_inclusion <- colMeans(bart_fit$varcount)
names(var_inclusion) <- colnames(x_train)
var_inclusion <- sort(var_inclusion, decreasing = TRUE)

# 6. RESULTS VISUALIZATION
# Plot variable importance
par(mar = c(5, 8, 4, 2))  # Adjust margins for long variable names
barplot(var_inclusion,
        horiz = TRUE,
        las = 1,           # Horizontal labels
        col = "skyblue",
        main = "BART Variable Importance",
        xlab = "Inclusion Frequency",
        cex.names = 0.8)

# 7. CONVERGENCE DIAGNOSTICS
# Plot RMSE over iterations
plot(bart_fit$sigma, 
     type = "l",
     xlab = "Iteration",
     ylab = "Residual SD (sigma)",
     main = "BART Convergence Diagnostic")

# 8. RESULTS SUMMARY
cat("--- BART Results ---\n")
cat("Test MSE:", round(test_mse, 3), "\n")
cat("\nVariable Inclusion Frequencies:\n")
print(var_inclusion)

# 9. COMPARISON WITH PREVIOUS METHODS
# (Optional: Compare with results from 8b-8e)
comparison <- data.frame(
  Method = c("Regression Tree", "Pruned Tree", "Bagging", "Random Forest", "BART"),
  Test_MSE = c(4.92, 4.85, 2.68, 2.51, round(test_mse, 2))  # Replace with your actual values
)
cat("\nComparison of Methods:\n")
print(comparison)

# 10. SAVE OUTPUT 
png("bart_results.png", width = 1200, height = 800)
par(mfrow = c(1, 2))
barplot(var_inclusion, horiz = TRUE, las = 1, main = "Variable Importance")
plot(bart_fit$sigma, type = "l", main = "Convergence Diagnostic")
dev.off()