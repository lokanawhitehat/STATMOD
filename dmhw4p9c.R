#  9(c)

# 1. INITIALIZATION
if (!require(tree)) install.packages("tree")
if (!require(ISLR)) install.packages("ISLR")
library(tree)
library(ISLR)

# 2. LOAD DATA AND BUILD TREE 
if (!exists("oj_tree")) {
  data(OJ)
  set.seed(123)
  train_indices <- sample(1:nrow(OJ), 800)
  train_data <- OJ[train_indices, ]
  oj_tree <- tree(Purchase ~ ., data = train_data)
}

# 3. PRINT TREE STRUCTURE
cat("\n=== COMPLETE TREE STRUCTURE ===\n")
print(oj_tree)

# 4. IMPROVED RULE EXTRACTION FUNCTION
extract_rule <- function(node_line) {
  # Extract just the splitting rule portion
  rule <- sub("^\\s*\\d+\\)\\s*", "", node_line)  # Remove node number
  rule <- sub("\\s*\\*\\s*$", "", rule)           # Remove terminal marker
  rule <- sub("\\s*\\d+.*$", "", rule)            # Remove stats after rule
  trimws(rule)                                    # Clean whitespace
}

# 5. TERMINAL NODE SUMMARY
cat("\n=== TERMINAL NODE SUMMARY ===\n")
terminal_nodes <- rownames(oj_tree$frame)[oj_tree$frame$var == "<leaf>"]
node_table <- data.frame(
  NodeID = terminal_nodes,
  N = oj_tree$frame[terminal_nodes, "n"],
  CH_Prob = round(oj_tree$frame[terminal_nodes, "yprob"][, 1], 4),
  PredClass = ifelse(oj_tree$frame[terminal_nodes, "yval"] == 1, "CH", "MM"),
  stringsAsFactors = FALSE
)

# Add clean rules
tree_text <- capture.output(print(oj_tree))
node_table$Rule <- sapply(terminal_nodes, function(n) {
  node_line <- grep(paste0("^\\s*", n, "\\)"), tree_text, value = TRUE)
  if (length(node_line) > 0) extract_rule(node_line) else "Unknown"
})

print(node_table, right = FALSE)

# 6. NODE INTERPRETATION FUNCTION
interpret_node <- function(tree, node_id) {
  node_id <- as.character(node_id)
  if (!node_id %in% rownames(tree$frame)) {
    cat("Node", node_id, "not found in tree\n")
    return()
  }
  
  node_info <- tree$frame[node_id, ]
  cat("\n=== INTERPRETING NODE", node_id, "===\n")
  cat("Node type:", ifelse(node_info$var == "<leaf>", "Terminal", "Split"), "\n")
  cat("Number of observations:", node_info$n, "\n")
  cat("Class probabilities: CH =", round(node_info$yprob[1], 4), 
      "MM =", round(node_info$yprob[2], 4), "\n")
  cat("Predicted class:", ifelse(node_info$yval == 1, "CH", "MM"), "\n")
  
  if (node_info$var == "<leaf>") {
    node_line <- grep(paste0("^\\s*", node_id, "\\)"), tree_text, value = TRUE)
    if (length(node_line) > 0) {
      cat("Decision rule:", extract_rule(node_line), "\n")
    }
  }
}

# 7. INTERPRET NODE 9
interpret_node(oj_tree, "9")

# 8. VISUALIZATION
par(mar = c(1, 1, 3, 1))
plot(oj_tree, 
     main = "OJ Purchase Classification Tree",
     sub = "Terminal nodes show predicted class")
text(oj_tree, 
     all = TRUE, 
     cex = 0.7, 
     pretty = 0, 
     xpd = TRUE)