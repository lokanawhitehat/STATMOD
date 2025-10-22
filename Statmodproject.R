# STEP 1A: Loading and Inspecting Data

# Loading the data
data <- read.csv("data.csv")

# Viewing the structure
str(data)

# Viewing the first few rows
head(data)

# STEP 1B: Comparing Outcome Distributions by Treatment Group

# Loading required library
library(ggplot2)

# Plotting histogram of achievement outcome (y) by treatment (z)
ggplot(data, aes(x = y, fill = factor(z))) +
  geom_histogram(alpha = 0.6, bins = 50, position = "identity") +
  labs(title = "Distribution of Outcome by Treatment Group",
       x = "Achievement (y)",
       y = "Count",
       fill = "Treatment (z)") +
  scale_fill_manual(labels = c("Control (z=0)", "Treated (z=1)"),
                    values = c("#D55E00", "#0072B2")) +
  theme_minimal()

# STEP 1C: Comparing Mean Achievement by Group

# Computing mean and standard deviation of y by treatment
aggregate(y ~ z, data = data, FUN = function(x) c(mean = mean(x), sd = sd(x), n = length(x)))

# Bar plot with error bars (standard deviation)
library(dplyr)

data %>%
  group_by(z) %>%
  summarise(mean_y = mean(y), sd_y = sd(y)) %>%
  ggplot(aes(x = factor(z), y = mean_y, fill = factor(z))) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_errorbar(aes(ymin = mean_y - sd_y, ymax = mean_y + sd_y), width = 0.2) +
  labs(title = "Mean Achievement by Treatment Group",
       x = "Treatment (z)", y = "Mean of y",
       fill = "Group") +
  scale_fill_manual(values = c("#D55E00", "#0072B2"),
                    labels = c("Control (z=0)", "Treated (z=1)")) +
  scale_x_discrete(labels = c("Control", "Treated")) +
  theme_minimal()

# STEP 2A: Checking Covariate Balance Before Matching

# Installing (only once, if not installed already)
install.packages("cobalt")
install.packages("tableone")

# Loading the libraries
library(cobalt)
library(tableone)

# Creating a formula for covariates
covariates <- c("selfrpt", "race", "gender", "fgen", "urban", 
                "mindset", "test", "sch_race", "pov", "size")

# Balance table (before matching)
bal.tab(as.formula(paste("z ~", paste(covariates, collapse = " + "))), 
        data = data, estimand = "ATT", un = TRUE)

# STEP 2B: Estimating Propensity Scores & Compute IPTW Weights

# Fitting logistic regression to estimate propensity scores
ps_model <- glm(z ~ selfrpt + race + gender + fgen + urban +
                  mindset + test + sch_race + pov + size,
                data = data, family = binomial)

# Adding predicted propensity scores to your dataset
data$pscore <- predict(ps_model, type = "response")

# Computing IPTW weights
data$weight <- ifelse(data$z == 1,
                      1 / data$pscore,
                      1 / (1 - data$pscore))

# Quick check on weights
summary(data$weight)

# STEP 2C: Checking Covariate Balance After Weighting

# Balance table after weighting
bal.tab(as.formula(paste("z ~", paste(covariates, collapse = " + "))),
        data = data, weights = data$weight, method = "weighting",
        estimand = "ATT")

# STEP 3: Estimating the Causal Effect (ATE) using Weighted Regression

# Estimating ATE using IPTW-weighted regression
ate_model <- lm(y ~ z, data = data, weights = weight)

# Summarize the model
summary(ate_model)


# STEP 4: Plotting ATE Estimate with Confidence Interval

# Extracting ATE and CI from model
coef_ate <- coef(summary(ate_model))["z", "Estimate"]
se_ate <- coef(summary(ate_model))["z", "Std. Error"]

lower_ci <- coef_ate - 1.96 * se_ate
upper_ci <- coef_ate + 1.96 * se_ate

# Creating a simple plot
library(ggplot2)

ate_df <- data.frame(
  estimate = coef_ate,
  lower = lower_ci,
  upper = upper_ci,
  group = "Treatment Effect (ATE)"
)

ggplot(ate_df, aes(x = group, y = estimate)) +
  geom_point(size = 4, color = "#0072B2") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2, color = "#0072B2") +
  ylim(0, max(upper_ci + 0.1)) +
  labs(title = "Estimated Treatment Effect on Achievement",
       y = "Average Treatment Effect (ATE)",
       x = "") +
  theme_minimal(base_size = 14)

#loveplot

love.plot(
  bal.tab(z ~ selfrpt + race + gender + fgen + urban +
            mindset + test + sch_race + pov + size,
          data = data,
          weights = data$weight,
          method = "weighting",
          estimand = "ATT"),
  thresholds = c(m = 0.1),
  abs = TRUE,
  colors = c("grey50", "#0072B2"),
  shapes = c(16, 17),
  var.order = "unadjusted",
  stat = "mean.diffs",
  stars = "std",
  title = "Covariate Balance: Unweighted vs IPTW"
)





