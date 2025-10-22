# Load required packages
library(speff2trial)
library(tidyverse)
library(glmnet)
library(sandwich)

# Data preparation (same as Part 5)
xvars <- c("age", "wtkg", "cd40", "karnof", "preanti") # Continuous variables
df <- ACTG175 %>%
  select(all_of(xvars), treat, cd420) %>%
  drop_na() %>%
  mutate(treat = as.numeric(treat)) # Ensure treat is numeric 0/1

# Prepare design matrix
X <- as.matrix(df[, xvars])
Y <- df$cd420
A <- df$treat
n <- nrow(df)
pi_hat <- mean(A) # Empirical probability of treatment

# Step 1: Fit outcome models (same as Part 5)
fit1 <- cv.glmnet(X[A == 1, ], Y[A == 1], alpha = 1)
fit0 <- cv.glmnet(X[A == 0, ], Y[A == 0], alpha = 1)

mu1 <- as.vector(predict(fit1, newx = X, s = "lambda.min"))
mu0 <- as.vector(predict(fit0, newx = X, s = "lambda.min"))

# Step 2: Compute AIPW estimator
aipw_est <- mean(
  (A * Y - (A - pi_hat) * mu1)/pi_hat -
    ((1 - A) * Y + (A - pi_hat) * mu0)/(1 - pi_hat)
)

# Step 3: Compute influence functions for variance
eif <- (
  (A * Y - (A - pi_hat) * mu1)/pi_hat - 
    ((1 - A) * Y + (A - pi_hat) * mu0)/(1 - pi_hat) - 
    aipw_est
)

# Step 4: Variance and CI
var_aipw <- var(eif)/n
ci_aipw <- aipw_est + c(-1.96, 1.96) * sqrt(var_aipw)

# Step 5: Compare with plug-in estimator from Part 5
tau_hat <- mean(mu1 - mu0)
var_tau <- var(mu1 - mu0 - tau_hat)/n + 
  mean((A/pi_hat * (Y - mu1))^2)/n + 
  mean(((1-A)/(1-pi_hat) * (Y - mu0))^2)/n
ci_plugin <- tau_hat + c(-1.96, 1.96) * sqrt(var_tau)

# Results comparison
results <- tibble(
  Estimator = c("Plug-in", "AIPW"),
  Estimate = c(tau_hat, aipw_est) %>% round(2),
  CI_95 = c(
    sprintf("[%.2f, %.2f]", ci_plugin[1], ci_plugin[2]),
    sprintf("[%.2f, %.2f]", ci_aipw[1], ci_aipw[2])
  ),
  SE = c(sqrt(var_tau), sqrt(var_aipw)) %>% round(2)
)

print(results)