#1

install.packages("speff2trial")  # If not already installed
library(speff2trial)



data(ACTG175)

head(ACTG175)  # View first few rows
str(ACTG175)   # Check variables and types


# Check missingness
cat("Missing cd420 values:", sum(is.na(ACTG175$cd420)), "\n")

# Plot
library(ggplot2)
ggplot(ACTG175[!is.na(ACTG175$cd420), ], aes(x = factor(treat), y = cd420)) + 
  geom_boxplot(outlier.color = "red") +
  labs(x = "Treatment Group", y = "CD4 Count at 20 Weeks", 
       title = "CD4 Distribution (n = 2139)") +
  scale_x_discrete(labels = c("0" = "Control", "1" = "Combo Therapy")) +
  theme_minimal()

# Statistical summary
tapply(ACTG175$cd420, ACTG175$treat, summary)
