library(glmnet)
library(MASS)

simulation_main <- function(train_n, # sample size for training set
                           test_n,  # sample size for test set / MSE replications
                           p_0,     # number of informative predictors
                           p_max,   # total number of predictors (informative + noise)
                           tau,     # strength of factors
                           p){      # number of predictors being used by each method
  
  simulate_list <- simulate_data(train_n = train_n,
                                 test_n = test_n,
                                 p_0 = p_0,
                                 p_max = p_max,
                                 tau = tau)
  
  X_train <- simulate_list$x_train
  y_train <- simulate_list$y_train
  X_test <- simulate_list$x_test
  y_test <- simulate_list$y_test
  
  results <- list()
  
  k_seq <- seq(0, min(train_n-1,p), 10)
  k_seq[1] <- 1
  
  for (k in k_seq) {
    namek <- paste('pca_k',k,sep='')
    results[namek] <- get_mse_pca(y_train,X_train[,1:p],y_test,X_test[,1:p],k = k)
  }
  
  results['lasso'] <- get_mse_lasso(y_train,X_train[,1:p],y_test,X_test[,1:p])
  results['pca_maxk'] <- get_mse_pca(y_train,X_train[,1:p],y_test,X_test[,1:p])
  results['pca_truek'] <- get_mse_pca(y_train,X_train[,1:p],y_test,X_test[,1:p],k = 3)
  results['ridge'] <- get_mse_ridge(y_train,X_train[,1:p],y_test,X_test[,1:p])
  results['pseudoOLS'] <- get_mse_pseudoOLS(y_train,X_train[,1:p],y_test,X_test[,1:p])
  
  return(results)

}

simulate_data <- function(train_n, # sample size for training set
                          test_n,  # sample size for test set / MSE replications
                          p_0,     # number of informative predictors
                          p_max,   # total number of predictors (informative + noise)
                          tau){    # strength of factors
  
  ###################################################################
  ########## True data generating process: 3-factor model ###########
  
  # total number of observations to be simulated
  t <- train_n + test_n
  
  # number of latent factors
  k <- 3          
  
  # Latent factors matrix (t x k), standard normal
  #f <- matrix(rnorm(t * k), nrow = t, ncol = k)      
  f <-  mvrnorm(n = t, 
                mu = matrix(0, nrow= k, ncol = 1), 
                Sigma = diag(x = 1, nrow = k, ncol = k))
  
  # Loadings for informative predictors (p_0 x k), standard normal
  #lambda_0 <- matrix(rnorm(p_0*k), nrow = p_0)
  lambda_0 <- mvrnorm(n = p_0, 
                      mu = matrix(0, nrow= k, ncol = 1),
                      Sigma = diag(x = 1, nrow = k, ncol = k))
  lambda <- lambda_0 * (p_0^(-tau))
  
  # Noise for informative predictors (t x p_0), standard normal
  #u <- matrix(rnorm(t*p_0), nrow = t, ncol = p_0)  
  u <- mvrnorm(n = t, 
               mu = matrix(0, nrow= p_0, ncol = 1), 
               Sigma = diag(x = 1, nrow = p_0, ncol = p_0))
  
  # Informative predictors (t x p_0), linear combination of lambda, f and u
  x_inform <- f %*% t(lambda) + u                  
  
  # Noise predictors: pure white noise (t x (p_max-p_0)), standard normal
  x_noise <- matrix(rnorm(t*(p_max-p_0)), nrow = t, ncol = (p_max-p_0))
  
  # Combine all predictors (t x p_max)
  X <- cbind(x_inform, x_noise)
  colnames(X) <- paste("V",seq(1,p_max),sep='')
  
  # Noise for outcome (t x 1), standard normal
  epsilon <- matrix(rnorm(t), nrow = t, ncol = 1)
  
  # Coefficients for each latent factor in outcome equation (k x 1), fixed number
  rho <- rep(1, k)
  
  # Outcome: y = f * rho + epsilon, linear combination of latent factors, rho and epsilon
  y <- f %*% rho + epsilon
  
  ###################################################################
  ############ Separate into training and test/new set ##############
  
  train <- sample(1:t, train_n)
  test <- (-train)
  
  return(list(y_train = y[train],
              x_train = X[train,],
              y_test = y[test],
              x_test = X[test,] # in the paper, it is called X_new
  ))
}

get_mse_pseudoOLS <- function(y.train,x.train,y.test,x.test){
  
  # Estimate coefficients using pseudo-OLS
  beta_hat <- ginv(as.matrix(x.train)) %*% y.train  # ginv() is the pseudoinverse
  
  # Out-sample predictions
  Y_hat <- x.test %*% beta_hat
  
  # Mean Squared Error
  mse <- mean((y.test - Y_hat)^2)
  
  return(mse)
}

get_mse_ridge <- function(y.train,x.train,y.test,x.test){
  
  if (is.null(ncol(x.train))) {
    
    ridge_mod <- lm(y.train ~ x.train)
    ridge_pred <- predict(ridge_mod, new_data = x.test)
    mse <- mean((y.test - ridge_pred)^2)
    
  } else {
    
    ridge_mod <- cv.glmnet(x.train, y.train, alpha = 0)
    mse <- mean((predict(ridge_mod, x.test, s = "lambda.min") - y.test)^2)
    
  }
  
  return(mse)
}

get_mse_lasso <- function(y.train,x.train,y.test,x.test){
  
  if (is.null(ncol(x.train))) {
    
    lasso.mod <- lm(y.train ~ x.train)
    lasso.pred <- predict(lasso.mod, new_data = x.test)
    
  } else {
    
    cv.out <- cv.glmnet(x.train, y.train, alpha = 1, nfolds = 10)
    bestlam <- cv.out$lambda.min
    lasso.mod <- glmnet(x.train, y.train, alpha = 1, lambda = bestlam)
    lasso.pred <- predict(lasso.mod, newx = x.test)
    
  } 
  
  mse <- mean((y.test - lasso.pred)^2)
  
  return(mse)
}

get_mse_pca <- function(y.train,x.train,y.test,x.test,k = length(y.train)-1){
  
  # Calculate PCA
  pr.out <- prcomp(x.train, scale = TRUE, rank. = k)
  
  # Get in-sample factors as input for regression
  x.pca.train <- data.frame(pr.out$x) 
  pca.reg <- lm(y ~ ., data = data.frame(y=y.train,x.pca.train)) 
  
  # Get out-sample factors as input for prediction
  x.pca.test <- data.frame(predict(pr.out, data.frame(x.test)))
  pca.pred <- predict(pca.reg, newdata = x.pca.test)
  
  mse <- mean((pca.pred - y.test)^2)
  
  return(mse)
}

get_mse_pca_bestk <- function(y.train,x.train,y.test,x.test,p){
  
  k_seq <- seq(0, min(length(y.train)-1,p), 10)
  k_seq[1] <- 1
  mse_list <- c()
  
  for (k in k_seq) {
    
  # Calculate PCA
  pr.out <- prcomp(x.train, scale = TRUE, rank. = k)
  
  # Get in-sample factors as input for regression
  x.pca.train <- data.frame(pr.out$x) 
  pca.reg <- lm(y ~ ., data = data.frame(y=y.train,x.pca.train)) 
  
  # Get out-sample factors as input for prediction
  x.pca.test <- data.frame(predict(pr.out, data.frame(x.test)))
  pca.pred <- predict(pca.reg, newdata = x.pca.test)
  
  mse_list <- c(mse_list, mean((pca.pred - y.test)^2))
  
  }
  
  return(min(mse_list))
}

scenario1_plot <- function(results_df,p_0,p_max,case_n,ylim_min,ylim_max){
  
  case_title <- ifelse(case_n %in% c(1,2),
                       "Use all p regressors, very weak factors (tau = 1/2)",
                       "Use all p regressors, relatively strong factors (tau = 1/4)")
  
  best_k_var <- (results_df %>% 
                   filter(case == case_n) %>% 
                   dplyr::group_by(case) %>% 
                   summarize_all(function(x) min(x, na.rm=TRUE)) %>% 
                   dplyr::ungroup() %>%
                   select(starts_with('pca_k')) %>% 
                   which.min() %>% names())[1]
  
  chart_df <- results_df %>% 
    filter(case == case_n) 
  chart_df['pca_bestk'] <- chart_df[best_k_var]
  
  plt <- ggplot(chart_df, aes(p)) +
    geom_line(aes(y=lasso, color="Lasso"),linewidth=0.9) +
    geom_vline(aes(xintercept = p_0, color = "p_0"), linetype="dotted", linewidth=1.5) + labs(color='')  +
    geom_line(aes(y=pca_bestk, color='PCA, best k'),linewidth=0.9) +
    geom_line(aes(y=pca_maxk, color='PCA, max k'),linewidth=0.9) +
    geom_line(aes(y=pca_truek, color='PCA, true k'),linewidth=0.9) +
    geom_line(aes(y=pseudoOLS, color='Pseudo-OLS'),linewidth=0.9) +
    geom_line(aes(y=ridge, color='Ridge'),linewidth=0.9) +
    coord_cartesian(ylim=c(ylim_min, ylim_max)) +
    ylab('MSE') +
    ggtitle(case_title) +
    theme_minimal() + 
    scale_color_manual( values = c(Lasso = "#e58606", 
                                   p_0 = "red",
                                   `PCA, best k` = "#52bca3",
                                   `PCA, max k` = "#24796c",
                                   `PCA, true k` = "#99c945",
                                   `Pseudo-OLS` = "#cc61b0",
                                   Ridge = "#ed645a"),
                        labels = c(Lasso = 'Lasso',
                                   p_0 = 'p0',
                                   `PCA, best k` = paste('PCA, best k (',str_split(best_k_var,
                                                                                   'pca_k')[[1]][2],')',sep=''),
                                   `PCA, max k` = 'PCA, max k',
                                   `PCA, true k` = 'PCA, true k',
                                   `Pseudo-OLS` = 'Pseudo-OLS',
                                   Ridge = 'Ridge'))
  return(plt)
}

get_simulation_summary_p <- function(simulation_output,p,case_n){
  
  simulation_summary_p <- sapply(as.data.frame(t(simulation_output)), 
                                 function(x) mean(as.numeric(x)))
  
  simulation_results_df_p <- as.data.frame(cbind(case = case_n,
                                                 p = p,
                                                 t(as.data.frame(simulation_summary_p))))
  
  row.names(simulation_results_df_p) <- NULL
  
  return(simulation_results_df_p)
}

scenario1_plot_ppt <- function(results_df,p_0,p_max,case_n,ylim_min,ylim_max){
  
  best_k_var <- (results_df %>% 
                   filter(case == case_n) %>% 
                   dplyr::group_by(case) %>% 
                   summarize_all(function(x) min(x, na.rm=TRUE)) %>% 
                   dplyr::ungroup() %>%
                   select(starts_with('pca_k')) %>% 
                   which.min() %>% names())[1]
  
  chart_df <- results_df %>% 
    filter(case == case_n) 
  chart_df['pca_bestk'] <- chart_df[best_k_var]
  
  plt <- ggplot(chart_df, aes(p)) +
    geom_line(aes(y=lasso, color="Lasso"),linewidth=2) +
    geom_vline(aes(xintercept = p_0, color = "p_0"), linetype="dotted", linewidth=2) + labs(color='')  +
    geom_line(aes(y=pca_bestk, color='PCA, best k'),linewidth=2) +
    geom_line(aes(y=pca_maxk, color='PCA, max k'),linewidth=2) +
    geom_line(aes(y=pca_truek, color='PCA, true k'),linewidth=2) +
    geom_line(aes(y=pseudoOLS, color='Pseudo-OLS'),linewidth=2) +
    geom_line(aes(y=ridge, color='Ridge'),linewidth=2) +
    coord_cartesian(ylim=c(ylim_min, ylim_max)) +
    ylab('MSE') +
    ggtitle('') +
    theme_minimal() + 
    theme(axis.text.x = element_text(size = 20),
          axis.text.y = element_text(size = 20),
          axis.title.x = element_text(size = 20),
          axis.title.y = element_text(size = 20)) +
    scale_color_manual( values = c(Lasso = "#e58606", 
                                   p_0 = "red",
                                   `PCA, best k` = "#52bca3",
                                   `PCA, max k` = "#24796c",
                                   `PCA, true k` = "#99c945",
                                   `Pseudo-OLS` = "#cc61b0",
                                   Ridge = "#ed645a"),
                        labels = c(Lasso = 'Lasso',
                                   p_0 = 'p0',
                                   `PCA, best k` = paste('PCA, best k (',str_split(best_k_var,
                                                                                   'pca_k')[[1]][2],')',sep=''),
                                   `PCA, max k` = 'PCA, max k',
                                   `PCA, true k` = 'PCA, true k',
                                   `Pseudo-OLS` = 'Pseudo-OLS',
                                   Ridge = 'Ridge'), guide="none") 
  return(plt)
}



