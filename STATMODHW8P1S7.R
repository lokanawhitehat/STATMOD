
# Verifying model intercepts and equivalence of plug-in/AIPW estimators

# Load required packages
library(speff2trial)
library(tidyverse)
library(glmnet)
library(broom)

# 1. DATA PREPARATION --------------------------------------------------------
df <- ACTG175 %>%
  select(age, wtkg, cd40, karnof, preanti, treat, cd420) %>%
  drop_na() %>%
  mutate(treat = as.numeric(treat)) # Ensure treatment is numeric (0/1)

# Create design matrix (add intercept column)
X <- model.matrix(~ age + wtkg + cd40 + karnof + preanti, data = df)
Y <- df$cd420
A <- df$treat
n <- nrow(df)
pi_hat <- mean(A) # Overall treatment probability

# 2. CHECK RESIDUALS WITHOUT INTERCEPT ---------------------------------------
cat("\n=== Part 7a: Checking Residual Means ===\n")

# Fit models WITHOUT explicit intercept
fit1_no_int <- cv.glmnet(X[A==1,-1], Y[A==1], alpha=1, intercept=FALSE)
fit0_no_int <- cv.glmnet(X[A==0,-1], Y[A==0], alpha=1, intercept=FALSE)

# Calculate residuals
resid1_no_int <- Y[A==1] - predict(fit1_no_int, X[A==1,-1], s="lambda.min")
resid0_no_int <- Y[A==0] - predict(fit0_no_int, X[A==0,-1], s="lambda.min")

# Print results
cat("Mean residuals WITHOUT intercept:\n")
cat(" - Treated (A=1):", mean(resid1_no_int), "\n")
cat(" - Control (A=0):", mean(resid0_no_int), "\n")

# 3. FIT MODELS WITH INTERCEPTS ----------------------------------------------
cat("\n=== Part 7b: Refitting With Intercepts ===\n")

# Fit models WITH intercepts
fit1 <- cv.glmnet(X[A==1,], Y[A==1], alpha=1, intercept=TRUE)
fit0 <- cv.glmnet(X[A==0,], Y[A==0], alpha=1, intercept=TRUE)

# Check residuals
resid1 <- Y[A==1] - predict(fit1, X[A==1,], s="lambda.min")
resid0 <- Y[A==0] - predict(fit0, X[A==0,], s="lambda.min")

cat("Mean residuals WITH intercept:\n")
cat(" - Treated (A=1):", mean(resid1), "\n")
cat(" - Control (A=0):", mean(resid0), "\n")

# 4. COMPUTE BOTH ESTIMATORS -------------------------------------------------
cat("\n=== Part 7c: Comparing Estimators ===\n")

# Predict potential outcomes
mu1 <- predict(fit1, X, s="lambda.min")
mu0 <- predict(fit0, X, s="lambda.min")

# Plug-in estimator
tau_plugin <- mean(mu1 - mu0)

# AIPW estimator
aipw_est <- mean(
  (A*Y - (A - pi_hat)*mu1)/pi_hat - 
    ((1-A)*Y + (A - pi_hat)*mu0)/(1-pi_hat)
)

# 5. VERIFY EQUIVALENCE ------------------------------------------------------
cat("\n=== Part 7d: Equivalence Verification ===\n")

# Check numerical equivalence
equivalence <- all.equal(tau_plugin, aipw_est, tolerance=1e-10)

# Theoretical explanation
ipw_term1 <- mean((A/pi_hat)*(Y - mu1))
ipw_term2 <- mean(((1-A)/(1-pi_hat))*(Y - mu0))

cat("Plug-in estimate:", tau_plugin, "\n")
cat("AIPW estimate:", aipw_est, "\n")
cat("Difference:", tau_plugin - aipw_est, "\n\n")

cat("Theoretical terms that would break equivalence:\n")
cat(" - IPW adjustment term 1:", ipw_term1, "\n")
cat(" - IPW adjustment term 2:", ipw_term2, "\n\n")

cat("Equivalence holds because:\n")
cat("1. Models include intercepts (residual means ≈ 0)\n")
cat("2. Using constant π̂ =", pi_hat, "(not π̂(X))\n")
cat("3. Verification:", ifelse(equivalence, "SUCCESS", "FAILED"), "\n")

# 6. FINAL RESULTS TABLE -----------------------------------------------------
results <- tibble(
  `Check` = c("Residual mean (A=1)", 
              "Residual mean (A=0)",
              "Estimator equivalence"),
  `Value` = c(mean(resid1),
              mean(resid0),
              equivalence),
  `Requirement` = c("≈0 (intercept present)",
                    "≈0 (intercept present)",
                    "Plug-in ≈ AIPW when π̂ constant")
)

print(results)