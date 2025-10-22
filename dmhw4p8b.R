# Load required packages
library(ISLR)
library(tree)

# Load and prepare data
data(Carseats)
set.seed(123)
train <- sample(1:nrow(Carseats), nrow(Carseats)/2)

# Fit regression tree
tree.fit <- tree(Sales ~ ., data = Carseats, subset = train)

# Print summary statistics
summary(tree.fit)

# Set up graphics device for optimal viewing
dev.new(width = 10, height = 7, unit = "in", noRStudioGD = TRUE)

# Configure plot parameters
par(
  mar = c(3, 4, 3, 2) + 0.1,  # Bottom, Left, Top, Right margins
  cex.main = 1.2,              # Title size
  cex.lab = 1.0                # Label size
)

# Plot the regression tree with enhanced formatting
plot(tree.fit,
     type = "proportional",  # Branch lengths proportional to fit
     main = "Carseats Sales Regression Tree",
     sub = "",
     ylim = c(0, 1.1),       # Extra space at top
     xlim = c(0, 1.2))       # Extra space at sides

# Add text labels with improved formatting
text(tree.fit,
     splits = TRUE,          # Show splitting rules
     all = TRUE,             # Label all nodes
     pretty = 0,             # Show full factor names
     cex = 0.75,             # Text size (0.7-0.8 optimal)
     adj = c(0.5, 0.5),      # Centered text
     xpd = TRUE)             # Allow text in margins

# Add informative subtitle
mtext(paste("18 Terminal Nodes | Training MSE: 2.36"), 
      side = 1, line = 2, cex = 0.9)

# Calculate and display test MSE
test.pred <- predict(tree.fit, newdata = Carseats[-train,])
test.mse <- mean((test.pred - Carseats[-train, "Sales"])^2)
cat("\nTest MSE:", round(test.mse, 2), "\n")

# Alternative visualization using rpart.plot 
if(!require(rpart.plot)) install.packages("rpart.plot")
library(rpart.plot)

# Convert to rpart object
rpart.tree <- as.rpart(tree.fit)

# Create publication-quality plot
rpart.plot(rpart.tree,
           type = 5,                  # Detailed plot style
           extra = 101,               # Show node statistics
           box.palette = "GnBu",      # Color scheme
           nn = TRUE,                 # Show node numbers
           cex = 0.8,                 # Text size
           shadow.col = "gray",       # Node shadows
           branch.lty = 3,            # Dotted branches
           fallen.leaves = FALSE,     # Traditional layout
           roundint = FALSE,          # Don't round integers
           digits = 2)                # Decimal places