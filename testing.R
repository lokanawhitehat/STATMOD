# --- Required Libraries ---
install_if_missing <- function(pkg) {
  if (!require(pkg, character.only = TRUE)) install.packages(pkg, quiet = TRUE)
}
pkgs <- c("quantmod", "TTR", "glmnet", "ggplot2")
invisible(lapply(pkgs, install_if_missing))
invisible(lapply(pkgs, library, character.only = TRUE))

# --- Download NVDA Data & Create Features ---
getSymbols("NVDA", from = "2020-01-01", to = Sys.Date())
nvda_close <- Cl(NVDA)
nvda_df <- data.frame(date = index(nvda_close), price = as.numeric(nvda_close))

nvda_df$return <- c(NA, diff(log(nvda_df$price)))
nvda_df$lag1 <- lag(nvda_df$return, 1)
nvda_df$lag2 <- lag(nvda_df$return, 2)
nvda_df$sma5 <- SMA(nvda_df$price, 5)
nvda_df$rsi <- RSI(nvda_df$price)
nvda_df$macd <- MACD(nvda_df$price)[, 1]
nvda_df <- na.omit(nvda_df)

# --- Add Noise Predictors to Ensure p > n ---
set.seed(123)
n_obs <- nrow(nvda_df)
num_noise <- 1300
noise_mat <- matrix(rnorm(n_obs * num_noise), nrow = n_obs)
colnames(noise_mat) <- paste0("noise_", 1:num_noise)
nvda_df <- cbind(nvda_df, noise_mat)

# --- Define Variables ---
real_vars <- c("lag1", "lag2", "sma5", "rsi", "macd")
X <- as.matrix(nvda_df[, c(real_vars, colnames(noise_mat))])
y <- nvda_df$return

# --- Train/Test Split ---
set.seed(42)
train_idx <- 1:floor(0.8 * n_obs)
X_train <- X[train_idx, ]
y_train <- y[train_idx]
X_test <- X[-train_idx, ]
y_test <- y[-train_idx]

# --- Model 1: Lasso ---
cv_lasso <- cv.glmnet(X_train, y_train, alpha = 1)
pred_lasso <- predict(cv_lasso, X_test, s = "lambda.min")
mse_lasso <- mean((y_test - pred_lasso)^2)

# --- Model 2: Ridge ---
cv_ridge <- cv.glmnet(X_train, y_train, alpha = 0)
pred_ridge <- predict(cv_ridge, X_test, s = "lambda.min")
mse_ridge <- mean((y_test - pred_ridge)^2)

# --- Model 3: PCA Regression (k = 3) ---
pca <- prcomp(X_train, scale. = TRUE)
k <- 3
X_train_pca <- pca$x[, 1:k]
X_test_pca <- scale(X_test, center = pca$center, scale = pca$scale) %*% pca$rotation[, 1:k]
lm_pca <- lm(y_train ~ ., data = as.data.frame(X_train_pca))
pred_pca <- predict(lm_pca, newdata = as.data.frame(X_test_pca))
mse_pca <- mean((y_test - pred_pca)^2)

# --- Model 4: Pseudo-OLS (with PCA denoising) ---
# Use 10 principal components as "denoised" version
X_train_pseudo <- pca$x[, 1:10]
X_test_pseudo <- scale(X_test, center = pca$center, scale = pca$scale) %*% pca$rotation[, 1:10]
lm_pseudo <- lm(y_train ~ ., data = as.data.frame(X_train_pseudo))
pred_pseudo <- predict(lm_pseudo, newdata = as.data.frame(X_test_pseudo))
mse_pseudo <- mean((y_test - pred_pseudo)^2)

# --- MSE Comparison Plot ---
mse_df <- data.frame(
  Method = c("Lasso", "Ridge", "PCA", "Pseudo-OLS (denoised)"),
  MSE = c(mse_lasso, mse_ridge, mse_pca, mse_pseudo)
)

mse_plot <- ggplot(mse_df, aes(x = Method, y = MSE, fill = Method)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = signif(MSE, 3)), vjust = -0.5) +
  theme_minimal() +
  ylab("Mean Squared Error") +
  ggtitle("Model Comparison on NVDA (High-Dimensional Case: p > n)") +
  theme(legend.position = "none")

print(mse_plot) 