# EXERCISE 9(a)

# 1. INITIALIZATION
rm(list = ls())  # Clear workspace
if (!require(ISLR)) install.packages("ISLR")
library(ISLR)

# 2. DATA LOADING AND INSPECTION
data(OJ)
cat("Original dataset dimensions:", dim(OJ), "\n")
cat("Purchase distribution:\n")
print(prop.table(table(OJ$Purchase)))  # Check class balance

# 3. DATA SPLITTING
set.seed(123)  # For reproducibility
train_indices <- sample(1:nrow(OJ), 800)  # Exactly 800 observations
test_indices <- setdiff(1:nrow(OJ), train_indices)

# Create train/test sets
train_data <- OJ[train_indices, ]
test_data <- OJ[test_indices, ]

# 4. DATA VERIFICATION
cat("\n--- Verification ---\n")
cat("Training set size:", nrow(train_data), "observations\n")
cat("Test set size:", nrow(test_data), "observations\n")
cat("Training set Purchase distribution:\n")
print(prop.table(table(train_data$Purchase)))
cat("Test set Purchase distribution:\n")
print(prop.table(table(test_data$Purchase)))

# 5. SAVE THE SPLITS 
save(train_indices, test_indices, file = "OJ_splits.RData")

# 6. OUTPURT
cat("\n--- Final Summary ---\n")
cat("Successfully created:\n")
train_ch_percent <- round(mean(train_data$Purchase == "CH") * 100, 1)
test_ch_percent <- round(mean(test_data$Purchase == "CH") * 100, 1)
cat("- Training set: 800 observations (", train_ch_percent, "% CH)\n", sep = "")
cat("- Test set: ", nrow(test_data), " observations (", test_ch_percent, "% CH)", sep = "")