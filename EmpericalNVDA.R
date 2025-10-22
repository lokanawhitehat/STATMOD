# --- Load Required Libraries ---
install_if_missing <- function(pkg) {
  if (!require(pkg, character.only = TRUE)) install.packages(pkg, quiet = TRUE)
}
packages <- c("quantmod", "TTR", "glmnet", "ggplot2")
lapply(packages, install_if_missing)
lapply(packages, library, character.only = TRUE)

# --- Load NVDA Data and Create Features ---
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

# --- Prepare Data for Modeling ---
X <- as.matrix(nvda_df[, c("lag1", "lag2", "sma5", "rsi", "macd")])
y <- nvda_df$return

set.seed(42)
n <- nrow(X)
train_index <- 1:floor(0.8 * n)
X_train <- X[train_index, ]
y_train <- y[train_index]
X_test <- X[-train_index, ]
y_test <- y[-train_index]

# --- Model 1: Lasso ---
cv_lasso <- cv.glmnet(X_train, y_train, alpha = 1)
pred_lasso <- predict(cv_lasso, X_test, s = "lambda.min")
mse_lasso <- mean((y_test - pred_lasso)^2)

# --- Model 2: Ridge ---
cv_ridge <- cv.glmnet(X_train, y_train, alpha = 0)
pred_ridge <- predict(cv_ridge, X_test, s = "lambda.min")
mse_ridge <- mean((y_test - pred_ridge)^2)

# --- Model 3: PCA ---
pca <- prcomp(X_train, scale. = TRUE)
k <- 3
X_train_pca <- pca$x[, 1:k]
X_test_pca <- scale(X_test, center = pca$center, scale = pca$scale) %*% pca$rotation[, 1:k]

X_train_pca_df <- as.data.frame(X_train_pca)
colnames(X_train_pca_df) <- paste0("PC", 1:k)

X_test_pca_df <- as.data.frame(X_test_pca)
colnames(X_test_pca_df) <- paste0("PC", 1:k)

lm_pca <- lm(y_train ~ ., data = X_train_pca_df)
pred_pca <- predict(lm_pca, newdata = X_test_pca_df)


mse_pca <- mean((y_test - pred_pca)^2)

# --- Model 4: Pseudo-OLS ---
lm_pseudo <- lm(y_train ~ ., data = as.data.frame(X_train))
pred_pseudo <- predict(lm_pseudo, newdata = as.data.frame(X_test))
mse_pseudo <- mean((y_test - pred_pseudo)^2)

# --- Compare MSEs ---
mse_df <- data.frame(
  Method = c("Lasso", "Ridge", "PCA", "Pseudo-OLS"),
  MSE = c(mse_lasso, mse_ridge, mse_pca, mse_pseudo)
)

# --- Plot MSE Comparison ---
mse_plot <- ggplot(mse_df, aes(x = Method, y = MSE, fill = Method)) +
  geom_col(width = 0.6) +
  theme_minimal() +
  ylab("Mean Squared Error") +
  ggtitle("Model Comparison on NVDA (Empirical Case)") +
  geom_text(aes(label = signif(MSE, digits = 3)), vjust = -0.5) +
  theme(legend.position = "none")

print(mse_plot)














