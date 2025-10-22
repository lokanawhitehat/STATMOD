library(speff2trial)
library(tidyverse)
library(glmnet)

# Data preparation
xvars <- c("age", "wtkg", "cd40", "karnof", "preanti")
df <- ACTG175 %>%
  select(all_of(xvars), treat, cd420) %>%
  drop_na() %>%
  mutate(treat = as.numeric(treat))

# Model fitting
X <- model.matrix(~ . - treat - cd420, data = df)[,-1]
Y <- df$cd420
A <- df$treat

fit1 <- cv.glmnet(X[A == 1, ], Y[A == 1], alpha = 1)
fit0 <- cv.glmnet(X[A == 0, ], Y[A == 0], alpha = 1)

# Prediction and effect estimation
mu1 <- as.numeric(predict(fit1, newx = X, s = "lambda.min"))
mu0 <- as.numeric(predict(fit0, newx = X, s = "lambda.min"))
tau_hat <- mean(mu1 - mu0)

# Robust variance estimation
resid1 <- Y[A == 1] - as.numeric(predict(fit1, X[A == 1, ], s = "lambda.min"))
resid0 <- Y[A == 0] - as.numeric(predict(fit0, X[A == 0, ], s = "lambda.min"))

var_tau <- var(mu1 - mu0)/nrow(df) + 
  mean((A/mean(A) * (Y - mu1))^2)/nrow(df) + 
  mean(((1-A)/mean(1-A) * (Y - mu0))^2)/nrow(df)

# Clean confidence interval calculation
ci <- tau_hat + c(-1.96, 1.96) * sqrt(as.numeric(var_tau))

# Professional results presentation
results <- tibble(
  `Treatment Effect` = round(tau_hat, 2),
  `95% CI` = sprintf("[%.2f, %.2f]", ci[1], ci[2]),
  `Standard Error` = round(sqrt(var_tau), 2)
) %>%
  rename_with(~str_replace_all(., "\\.", " "))

print(results)