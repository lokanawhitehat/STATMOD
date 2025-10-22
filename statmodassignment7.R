install.packages("Matching")

library(Matching)
data("lalonde")
a <- lalonde$treat
y <- lalonde$re78

boxplot(y ~ a, 
        names = c("Control", "Treated"),
        main = "Earnings in 1978 by Treatment Group",
        ylab = "Earnings in 1978",
        col = c("skyblue", "salmon"))


obs_stat <- mean(y[a == 1]) - mean(y[a == 0])


set.seed(123)
n_perm <- 10000
perm_stats <- replicate(n_perm, {
  permuted_a <- sample(a)
  mean(y[permuted_a == 1]) - mean(y[permuted_a == 0])
})

# p-value
p_value <- mean(abs(perm_stats) >= abs(obs_stat))
hist(perm_stats, main = "Randomization Distribution", xlab = "Difference in Means")
abline(v = obs_stat, col = "red", lwd = 2)
p_value


t.test(y ~ a)
