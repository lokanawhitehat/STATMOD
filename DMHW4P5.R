# Define p_hat (probability of class 1)
p_hat <- seq(0, 1, by = 0.01)

# Calculate metrics
Gini <- 2 * p_hat * (1 - p_hat)
Entropy <- -(p_hat * log(p_hat + 1e-10) + (1 - p_hat) * log(1 - p_hat + 1e-10))
Classification_Error <- 1 - pmax(p_hat, 1 - p_hat)

# Plot
plot(p_hat, Gini, type = "l", col = "red", ylab = "Impurity", xlab = "p_hat (Class 1 Probability)")
lines(p_hat, Entropy, col = "blue")
lines(p_hat, Classification_Error, col = "green")
legend("topright", legend = c("Gini", "Entropy", "Classification Error"), 
       col = c("red", "blue", "green"), lty = 1)