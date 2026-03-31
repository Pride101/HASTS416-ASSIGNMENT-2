# Load packages
library(igraph)

# Define the complete 7x7 transition matrix
P <- matrix(c(
  0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0,  # State 1
  1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0,  # State 2
  0.0, 0.0, 0.0, 0.4, 0.2, 0.2, 0.2,  # State 3
  0.0, 0.0, 0.0, 0.0, 0.2, 0.4, 0.4,  # State 4  
  0.3, 0.0, 0.0, 0.1, 0.3, 0.1, 0.2,  # State 5
  0.0, 0.0, 0.0, 0.2, 0.2, 0.3, 0.3,  # State 6
  0.0, 0.0, 0.0, 0.5, 0.2, 0.2, 0.1   # State 7
), nrow = 7, byrow = TRUE)

# State names
states <- c("State 1", "State 2", "State 3", "State 4", 
            "State 5", "State 6", "State 7")

# Create graph
g <- graph_from_adjacency_matrix(P, mode = "directed", weighted = TRUE, diag = TRUE)

# Add vertex and edge attributes
V(g)$name <- states
V(g)$label <- states
E(g)$label <- round(E(g)$weight, 2)
E(g)$width <- E(g)$weight * 5  # Thicker edges for higher probabilities

# Create a custom layout for better visualization
layout_matrix <- matrix(c(
  0, 2,    # State 1 (top)
  2, 2,    # State 2 (right top)
  0, 0,    # State 3 (center)
  -2, 0,   # State 4 (left)
  -1, -2,  # State 5 (bottom left)
  1, -2,   # State 6 (bottom right)
  2, -1    # State 7 (right bottom)
), ncol = 2, byrow = TRUE)

# Plot the full Markov chain with all probabilities
par(mfrow = c(1, 1), mar = c(2, 2, 3, 2))

plot(g,
     layout = layout_matrix,
     edge.arrow.size = 0.5,
     vertex.size = 45,
     vertex.color = "lightblue",
     vertex.frame.color = "darkblue",
     vertex.label.color = "black",
     vertex.label.cex = 0.9,
     edge.label = round(E(g)$weight, 2),
     edge.label.cex = 0.7,
     edge.label.color = "darkred",
     edge.color = "gray50",
     edge.curved = 0.2,
     edge.width = E(g)$weight * 5,
     main = "7-State Markov Chain\n(All Transition Probabilities Shown)")

# Add a legend
legend("bottomleft", 
       legend = c("Edge thickness ∝ probability"),
       lty = 1, 
       lwd = 2,
       col = c("gray50"),
       bty = "n",
       cex = 0.8)

# Print all transition probabilities
cat("=========================================\n")
cat("ALL TRANSITION PROBABILITIES\n")
cat("=========================================\n\n")

for(i in 1:nrow(P)) {
  cat(sprintf("%s:\n", states[i]))
  for(j in 1:ncol(P)) {
    if(P[i,j] > 0) {
      cat(sprintf("  → %s: %.1f\n", states[j], P[i,j]))
    }
  }
  cat("\n")
}

# Summary statistics
cat("=========================================\n")
cat("SUMMARY STATISTICS\n")
cat("=========================================\n\n")

cat("Total number of transitions:", sum(P > 0), "\n")
cat("Number of deterministic transitions (p = 1.0):", sum(P == 1.0), "\n")
cat("Number of probabilistic transitions (0 < p < 1):", sum(P > 0 & P < 1), "\n")
cat("Number of self-loops:", sum(diag(P) > 0), "\n")

cat("\nProbability ranges:\n")
cat("  p = 1.0:", sum(P == 1.0), "transitions\n")
cat("  0.3 ≤ p < 1.0:", sum(P >= 0.3 & P < 1.0), "transitions\n")
cat("  0.2 ≤ p < 0.3:", sum(P >= 0.2 & P < 0.3), "transitions\n")
cat("  0.1 ≤ p < 0.2:", sum(P >= 0.1 & P < 0.2), "transitions\n")
cat("  0 < p < 0.1:", sum(P > 0 & P < 0.1), "transitions\n")