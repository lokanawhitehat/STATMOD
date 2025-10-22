install.packages("ISLR2")
install.packages("gbm")
install.packages("randomForest")
install.packages("dplyr")


# Load required libraries
library(ISLR2)    # For the Hitters data
library(gbm)      # For boosting
library(randomForest)  # For bagging
library(dplyr)

# Load the Hitters data
data(Hitters)

# Check the data
head(Hitters)

# Remove missing Salary rows
Hitters_clean <- Hitters %>% filter(!is.na(Salary))

# Log-transform Salary
Hitters_clean$Salary <- log(Hitters_clean$Salary)

# Create training and test sets
train_indices <- 1:200
train_data <- Hitters_clean[train_indices, ]
test_data <- Hitters_clean[-train_indices, ]

# Define X and Y
x_train <- train_data %>% select(-Salary)
y_train <- train_data$Salary

x_test <- test_data %>% select(-Salary)
y_test <- test_data$Salary

# Grid of shrinkage values
shrinkage_values <- c(0.001, 0.01, 0.05, 0.1, 0.2)

train_mse <- c()

for (lambda in shrinkage_values) {
  set.seed(1)
  boost_model <- gbm(Salary ~ ., data=train_data, distribution="gaussian",
                     n.trees=1000, shrinkage=lambda)
  pred_train <- predict(boost_model, newdata=train_data, n.trees=1000)
  mse_train <- mean((pred_train - y_train)^2)
  train_mse <- c(train_mse, mse_train)
}

# Plot
plot(shrinkage_values, train_mse, type="b",
     xlab="Shrinkage Value", ylab="Training MSE", main="Training MSE vs Shrinkage")

# Linear regression model
lm_model <- lm(Salary ~ ., data=train_data)
lm_pred <- predict(lm_model, newdata=test_data)
lm_test_mse <- mean((lm_pred - y_test)^2)

# Output
lm_test_mse


# Bagging (random forest with mtry = number of predictors)
set.seed(1)
bagging_model <- randomForest(Salary ~ ., data=train_data, mtry=ncol(x_train))

# Predictions
bagging_pred <- predict(bagging_model, newdata=test_data)
bagging_test_mse <- mean((bagging_pred - y_test)^2)

# Output
bagging_test_mse


# Now plot Test MSE
test_mse <- c()

for (lambda in shrinkage_values) {
  set.seed(1)
  boost_model <- gbm(Salary ~ ., data=train_data, distribution="gaussian",
                     n.trees=1000, shrinkage=lambda)
  pred_test <- predict(boost_model, newdata=test_data, n.trees=1000)
  mse_test <- mean((pred_test - y_test)^2)
  test_mse <- c(test_mse, mse_test)
}

# Plot Test MSE vs Shrinkage
plot(shrinkage_values, test_mse, type="b",
     xlab="Shrinkage Value", ylab="Test MSE", main="Test MSE vs Shrinkage")
