# Load required packages
library(speff2trial)
library(dplyr)

# Load and prepare data
data(ACTG175)
a <- ACTG175$treat  # Treatment indicator (0 = control, 1 = treated)
y <- ACTG175$cd420  # CD4 count at 20 weeks

# Remove missing outcomes (if any)
data_clean <- data.frame(a, y) %>% filter(!is.na(y))
a_clean <- data_clean$a
y_clean <- data_clean$y

# Calculate group sizes
n <- length(y_clean)
n1 <- sum(a_clean == 1)
n0 <- n - n1

# Calculate group means
y1 <- y_clean[a_clean == 1]
y0 <- y_clean[a_clean == 0]
mean_diff <- mean(y1) - mean(y0)

# Calculate Neyman's conservative variance
var_y1 <- var(y1)
var_y0 <- var(y0)
var_tau <- var_y1/n1 + var_y0/n0

# 95% confidence interval
ci_lower <- mean_diff - 1.96 * sqrt(var_tau)
ci_upper <- mean_diff + 1.96 * sqrt(var_tau)

# Print results
cat("Point estimate (difference in means):", round(mean_diff, 2), "\n")
cat("95% CI: [", round(ci_lower, 2), ", ", round(ci_upper, 2), "]", sep = "")