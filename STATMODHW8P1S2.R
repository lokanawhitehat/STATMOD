library(speff2trial)
library(tableone)  # For balance assessment
library(ggplot2)
data(ACTG175)

xvars <- c("age", "wtkg", "hemo", "homo", "drugs", "karnof", "oprior", 
           "z30", "zprior", "preanti", "race", "gender", "str2", "strat", 
           "symptom", "cd40")

# Create a balance table with SMD
balance_table <- CreateTableOne(
  vars = xvars, 
  strata = "treat", 
  data = ACTG175, 
  test = FALSE  # Skip hypothesis tests
)

# Print results with SMD
print(balance_table, smd = TRUE)

# Example: Baseline CD4 by treatment
ggplot(ACTG175, aes(x = cd40, fill = factor(treat))) + 
  geom_density(alpha = 0.5) +
  labs(title = "Baseline CD4 Distribution by Treatment Group",
       x = "Baseline CD4 Count", 
       fill = "Treatment")