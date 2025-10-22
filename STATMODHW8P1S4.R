# Load data and clean (same as Part 3)
library(speff2trial)
data(ACTG175)
a <- ACTG175$treat
y <- ACTG175$cd420
data_clean <- data.frame(a, y) %>% filter(!is.na(y))
a_clean <- data_clean$a
y_clean <- data_clean$y

# Key values
n <- length(y_clean)
n1 <- sum(a_clean == 1)
n0 <- n - n1
pi_true <- 0.6  # Given true probability
pi_hat <- n1/n  # Empirical probability

# Point estimate (same as Part 3)
y1 <- y_clean[a_clean == 1]
y0 <- y_clean[a_clean == 0]
mean_diff <- mean(y1) - mean(y0)

# Variance estimators
var_y1 <- var(y1)
var_y0 <- var(y0)

# 1) Using true pi = 0.6
var_true_pi <- var_y1/(n * pi_true) + var_y0/(n * (1 - pi_true)) - (mean_diff^2)/n
ci_true_pi <- mean_diff + c(-1.96, 1.96) * sqrt(var_true_pi)

# 2) Using empirical pi_hat = n1/n
var_emp_pi <- var_y1/(n * pi_hat) + var_y0/(n * (1 - pi_hat)) - (mean_diff^2)/n
ci_emp_pi <- mean_diff + c(-1.96, 1.96) * sqrt(var_emp_pi)

# Results
results <- data.frame(
  Method = c("True π = 0.6", "Empirical π̂ = n1/n"),
  Point_Estimate = mean_diff,
  CI_Lower = c(ci_true_pi[1], ci_emp_pi[1]),
  CI_Upper = c(ci_true_pi[2], ci_emp_pi[2]),
  Variance = c(var_true_pi, var_emp_pi)
)

print(results)