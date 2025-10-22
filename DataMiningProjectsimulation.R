set.seed(123)

n <- 100        # sample size
p0 <- 20        # number of informative predictors
p_noise <- 80   # number of noise predictors
K <- 3          # number of latent factors

# Latent factors (n x K)
F <- matrix(rnorm(n * K), nrow = n, ncol = K)

# Loadings for informative predictors (p0 x K)
Lambda <- matrix(rnorm(p0 * K), nrow = p0)

# Informative predictors: X_I = F * Lambda' + small noise
XI <- F %*% t(Lambda) + matrix(rnorm(n * p0, sd = 0.1), nrow = n)

# Noise predictors: pure white noise
XN <- matrix(rnorm(n * p_noise), nrow = n)

# Combine all predictors
X <- cbind(XI, XN)
p <- ncol(X)

# Outcome: Y = F * rho + noise
rho <- rnorm(K)
Y <- F %*% rho + rnorm(n, sd = 0.5)


library(MASS)

# Estimate coefficients using pseudo-OLS
beta_hat <- ginv(X) %*% Y  # ginv() is the pseudoinverse

# In-sample predictions
Y_hat <- X %*% beta_hat

# Mean Squared Error
mse <- mean((Y - Y_hat)^2)
cat("Pseudo-OLS MSE:", round(mse, 4), "\n")


library(glmnet)

# Standardize X for glmnet
X_std <- scale(X)
Y_std <- scale(Y)

# Ridge regression
ridge_mod <- cv.glmnet(X_std, Y_std, alpha = 0)
ridge_mse <- mean((predict(ridge_mod, X_std, s = "lambda.min") - Y_std)^2)

# Lasso regression
lasso_mod <- cv.glmnet(X_std, Y_std, alpha = 1)
lasso_mse <- mean((predict(lasso_mod, X_std, s = "lambda.min") - Y_std)^2)

cat("Ridge MSE:", round(ridge_mse, 4), "\n")
cat("Lasso MSE:", round(lasso_mse, 4), "\n")


