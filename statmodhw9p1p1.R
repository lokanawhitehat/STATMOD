# =====================================================
# SETUP
# =====================================================
install.packages("ATbounds")
install.packages("AIPW")
library(ATbounds)
library(AIPW)
data(RHC)
RHC_data <- RHC

# =====================================================
# Q1. Plot Survival by RHC Group
# =====================================================
cat("\n--- Q1: Plot Survival by RHC ---\n")
boxplot(survival ~ RHC, data = RHC_data,
        main = "Survival by RHC Treatment",
        xlab = "RHC (0 = Control, 1 = Treated)",
        ylab = "Survival",
        col = c("lightblue", "salmon"))

# =====================================================
# Q2. Explore Covariates by RHC
# =====================================================
cat("\n--- Q2: Covariates by RHC ---\n")
boxplot(age ~ RHC, data = RHC_data, main = "Age by RHC", ylab = "Age")
cat("\nSex vs RHC\n"); print(table(RHC_data$RHC, RHC_data$sex_Female))
cat("\nCancer vs RHC\n"); print(table(RHC_data$RHC, RHC_data$ca_Yes))
cat("\nSepsis vs RHC\n"); print(table(RHC_data$RHC, RHC_data$cat2_MOSF_Sepsis))

# =====================================================
# Q3. Estimate ATE
# =====================================================
cat("\n--- Q3: Estimate ATE (IPW) ---\n")
ps_model <- glm(RHC ~ age + sex_Female + ca_Yes + cat2_MOSF_Sepsis, data = RHC_data, family = binomial)
RHC_data$pscore <- predict(ps_model, type = "response")
RHC_data$weight <- ifelse(RHC_data$RHC == 1, 1 / RHC_data$pscore, 1 / (1 - RHC_data$pscore))

treated <- RHC_data$RHC == 1
control <- RHC_data$RHC == 0
ATE_estimate <- with(RHC_data,
                     weighted.mean(survival[treated], weight[treated]) -
                       weighted.mean(survival[control], weight[control])
)
cat("Estimated ATE:\n"); print(ATE_estimate)

# =====================================================
# Q4. Estimate ATT
# =====================================================
cat("\n--- Q4: Estimate ATT ---\n")
RHC_data$att_weight <- ifelse(RHC_data$RHC == 0, RHC_data$pscore / (1 - RHC_data$pscore), 1)

ATT_estimate <- with(RHC_data,
                     weighted.mean(survival[RHC == 1], att_weight[RHC == 1]) -
                       weighted.mean(survival[RHC == 0], att_weight[RHC == 0])
)
cat("Estimated ATT:\n"); print(ATT_estimate)

# =====================================================
# Q5. AIPW Estimator
# =====================================================
cat("\n--- Q5: Estimate AIPW (ATE) ---\n")
install.packages("SuperLearner")
install.packages("cvTools")  # for generating folds
library(SuperLearner)
library(cvTools)

set.seed(123)

# Create 5-fold split
folds <- cvFolds(n = nrow(RHC_data), K = 5)
aipw_ests <- numeric(5)

for (k in 1:5) {
  cat("\nRunning Fold", k, "...\n")
  
  train_idx <- folds$subsets[folds$which != k]
  test_idx <- folds$subsets[folds$which == k]
  
  train_data <- RHC_data[train_idx, ]
  test_data <- RHC_data[test_idx, ]
  
  # Propensity score model: P(A=1|X)
  ps_model <- SuperLearner(
    Y = train_data$RHC,
    X = train_data[, c("age", "sex_Female", "ca_Yes", "cat2_MOSF_Sepsis")],
    family = binomial(),
    SL.library = c("SL.glm")
  )
  pi_hat <- predict(ps_model, newdata = test_data[, c("age", "sex_Female", "ca_Yes", "cat2_MOSF_Sepsis")])$pred
  
  # Outcome model: E[Y | A=a, X]
  mu1_model <- SuperLearner(
    Y = train_data$survival[train_data$RHC == 1],
    X = train_data[train_data$RHC == 1, c("age", "sex_Female", "ca_Yes", "cat2_MOSF_Sepsis")],
    family = binomial(),
    SL.library = c("SL.glm")
  )
  mu0_model <- SuperLearner(
    Y = train_data$survival[train_data$RHC == 0],
    X = train_data[train_data$RHC == 0, c("age", "sex_Female", "ca_Yes", "cat2_MOSF_Sepsis")],
    family = binomial(),
    SL.library = c("SL.glm")
  )
  
  mu1_hat <- predict(mu1_model, newdata = test_data[, c("age", "sex_Female", "ca_Yes", "cat2_MOSF_Sepsis")])$pred
  mu0_hat <- predict(mu0_model, newdata = test_data[, c("age", "sex_Female", "ca_Yes", "cat2_MOSF_Sepsis")])$pred
  
  A <- test_data$RHC
  Y <- test_data$survival
  
  # Compute AIPW score for fold k
  aipw_scores <- (A * (Y - mu1_hat)) / pi_hat + mu1_hat -
    ((1 - A) * (Y - mu0_hat)) / (1 - pi_hat) - mu0_hat
  aipw_ests[k] <- mean(aipw_scores)
}

# Average across folds
final_aipw <- mean(aipw_ests)
cat("\n--- Final AIPW Estimate (Average across 5 folds) ---\n")
print(final_aipw)


# =====================================================
# Q6. Positivity Check
# =====================================================
cat("\n--- Q6: Positivity Violations? ---\n")
hist(RHC_data$pscore, breaks = 30,
     main = "Propensity Score Distribution",
     xlab = "Propensity Score",
     col = "lightgreen")
cat("Summary of Propensity Scores:\n")
print(summary(RHC_data$pscore))

# =====================================================
# Q7. Bootstrap CI for ATE
# =====================================================
cat("\n--- Q7: 95% Bootstrap CI for ATE ---\n")
set.seed(123)
boot_ATE <- replicate(1000, {
  idx <- sample(1:nrow(RHC_data), replace = TRUE)
  data_boot <- RHC_data[idx, ]
  ps <- glm(RHC ~ age + sex_Female + ca_Yes + cat2_MOSF_Sepsis, data = data_boot, family = binomial)
  data_boot$pscore <- predict(ps, type = "response")
  data_boot$weight <- ifelse(data_boot$RHC == 1, 1 / data_boot$pscore, 1 / (1 - data_boot$pscore))
  
  treated <- data_boot$RHC == 1
  control <- data_boot$RHC == 0
  weighted.mean(data_boot$survival[treated], data_boot$weight[treated]) -
    weighted.mean(data_boot$survival[control], data_boot$weight[control])
})
ci <- quantile(boot_ATE, c(0.025, 0.975))
cat("95% CI for ATE (bootstrap):\n"); print(ci)

# =====================================================
# Q8. Conditions for Valid CI
# =====================================================
cat("\n--- Q8: Conditions for Valid Confidence Interval ---\n")
cat("Confidence interval is valid if n is large and:\n")
cat("- Propensity score and outcome models are correctly specified\n")
cat("- There is no extreme positivity violation (i.e., no pscore ~ 0 or 1)\n")
cat("- Regularity conditions for asymptotic normality hold\n")

# =====================================================
# Q9. Potential Unmeasured Confounders
# =====================================================
cat("\n--- Q9: Potential Unmeasured Confounders ---\n")
cat("- Socioeconomic status\n")
cat("- Hospital quality or physician discretion\n")
cat("- Undocumented comorbidities or severity scores\n")

# =====================================================
# Q10. Recommendation Based on ATE/ATT
# =====================================================
cat("\n--- Q10: Recommendation ---\n")
cat("If ATE/ATT show no benefit or harm, RHC should not be recommended broadly.\n")
cat("To make results more credible:\n")
cat("- Use ensemble models (e.g., SuperLearner)\n")
cat("- Perform subgroup or sensitivity analysis\n")
cat("- Adjust for additional confounders or use instrumental variables if possible\n")






