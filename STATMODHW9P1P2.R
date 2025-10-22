# -----------------------------------------------------
# PROBLEM 2: Propensity Score Conditioning Illustration
# -----------------------------------------------------
set.seed(42)

# Simulate covariates
n <- 5000
X1 <- rnorm(n)
X2 <- rbinom(n, 1, 0.5)

# Define true propensity score: P(A = 1 | X)
pi_X <- plogis(0.5 * X1 - 0.8 * X2)

# Assign treatment using true propensity score
A <- rbinom(n, 1, pi_X)

# Simulate potential outcomes (Y^0 and Y^1)
Y0 <- 0.5 + 0.3 * X1 + rnorm(n)
Y1 <- 0.5 + 0.3 * X1 + 2 + rnorm(n)

# Observed outcome
Y <- ifelse(A == 1, Y1, Y0)

# Check: Is A ⫫ Y^1 | X?  (by regressing A ~ Y1 + X1 + X2)
model_check1 <- glm(A ~ Y1 + X1 + X2, family = binomial)
summary(model_check1)  # Y1 should be insignificant

# Now: Regress A ~ Y1 + π(X) to check if A ⫫ Y^1 | π(X)
model_check2 <- glm(A ~ Y1 + pi_X, family = binomial)
summary(model_check2)  # Y1 should again be insignificant

# Compare coefficients of Y1
cat("\n--- Coefficient of Y1 in A ~ Y1 + X ---\n")
print(coef(summary(model_check1))["Y1", ])

cat("\n--- Coefficient of Y1 in A ~ Y1 + π(X) ---\n")
print(coef(summary(model_check2))["Y1", ])
