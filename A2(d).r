# Load packages
library(igraph)
library(expm)

# Define the transition matrix
P <- matrix(c(
  0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0,  # State 1
  1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0,  # State 2
  0.0, 0.0, 0.0, 0.4, 0.2, 0.2, 0.2,  # State 3
  0.0, 0.0, 0.0, 0.0, 0.2, 0.4, 0.4,  # State 4  
  0.3, 0.0, 0.0, 0.1, 0.3, 0.1, 0.2,  # State 5
  0.0, 0.0, 0.0, 0.2, 0.2, 0.3, 0.3,  # State 6
  0.0, 0.0, 0.0, 0.5, 0.2, 0.2, 0.1   # State 7
), nrow = 7, byrow = TRUE)

states <- c("State 1", "State 2", "State 3", "State 4", 
            "State 5", "State 6", "State 7")

# Since the chain has two closed classes, we need to analyze each separately

cat("=========================================\n")
cat("LIMITING PROBABILITY ANALYSIS\n")
cat("=========================================\n\n")

# First, verify the structure
cat("Chain Structure:\n")
cat("• Class A: {State 1, State 2} - Closed recurrent class\n")
cat("• Class B: {State 3, 4, 5, 6, 7} - Closed recurrent class\n")
cat("• No transitions between classes\n\n")

# Analyze Class A {1,2}
cat("=========================================\n")
cat("CLASS A: States 1 and 2\n")
cat("=========================================\n\n")

P_A <- P[1:2, 1:2]
cat("Transition matrix for Class A:\n")
print(P_A)

# Solve for stationary distribution of Class A
# π = πP, π1 + π2 = 1
# From equations: π1 = π2, π2 = π1, so π1 = π2 = 0.5

pi_A <- c(0.5, 0.5)
names(pi_A) <- states[1:2]

cat("\nStationary distribution for Class A:\n")
print(pi_A)
cat("\nInterpretation: In the long run, within Class A:\n")
cat("  • State 1: 50% of the time\n")
cat("  • State 2: 50% of the time\n")
cat("  • The chain alternates deterministically, so limiting probabilities are equal\n\n")

# Analyze Class B {3,4,5,6,7}
cat("=========================================\n")
cat("CLASS B: States 3, 4, 5, 6, 7\n")
cat("=========================================\n\n")

P_B <- P[3:7, 3:7]
cat("Transition matrix for Class B:\n")
print(round(P_B, 2))

# Solve for stationary distribution of Class B
# Solve π_B * P_B = π_B with sum(π_B) = 1
solve_stationary <- function(P) {
  k <- nrow(P)
  A <- t(P) - diag(k)
  A <- rbind(A, rep(1, k))
  b <- c(rep(0, k), 1)
  
  # Use solve for non-singular system
  pi <- solve(A[1:k, ], b[1:k])
  return(pi)
}

pi_B <- solve_stationary(P_B)
names(pi_B) <- states[3:7]

cat("\nStationary distribution for Class B:\n")
print(round(pi_B, 4))
cat("\nInterpretation: In the long run, within Class B:\n")
for(i in 1:length(pi_B)) {
  cat(sprintf("  • %s: %.1f%% of the time\n", names(pi_B)[i], pi_B[i] * 100))
}

# Verify that π_B * P_B = π_B
cat("\nVerification (π_B * P_B should equal π_B):\n")
pi_P_B <- pi_B %*% P_B
print(round(pi_P_B, 4))

# Overall limiting probabilities depend on initial distribution
cat("\n=========================================\n")
cat("OVERALL LIMITING PROBABILITIES\n")
cat("=========================================\n\n")

cat("Since the chain has two closed classes, the limiting probabilities\n")
cat("depend on the initial distribution:\n\n")

cat("If starting in Class A (States 1 or 2):\n")
limiting_A <- c(0.5, 0.5, 0, 0, 0, 0, 0)
names(limiting_A) <- states
print(round(limiting_A, 2))
cat("  → Limiting distribution: (0.5, 0.5, 0, 0, 0, 0, 0)\n\n")

cat("If starting in Class B (States 3-7):\n")
limiting_B <- c(0, 0, pi_B[1], pi_B[2], pi_B[3], pi_B[4], pi_B[5])
names(limiting_B) <- states
print(round(limiting_B, 4))
cat(sprintf("  → Limiting distribution: (0, 0, %.4f, %.4f, %.4f, %.4f, %.4f)\n\n", 
            pi_B[1], pi_B[2], pi_B[3], pi_B[4], pi_B[5]))

cat("If starting with a mixed distribution α on Class A and (1-α) on Class B:\n")
cat("  → Limiting distribution = α * π_A + (1-α) * π_B\n\n")

# Ergodic check
cat("=========================================\n")
cat("ERGODICITY CHECK\n")
cat("=========================================\n\n")

cat("A Markov chain is ergodic if it is:\n")
cat("  1. Irreducible (one communication class)\n")
cat("  2. Aperiodic (period = 1 for all states)\n")
cat("  3. Positive recurrent (all states recurrent)\n\n")

cat("This chain is NOT ergodic because:\n")
cat("  ✗ NOT irreducible: Two closed communication classes exist\n")
cat("    - Class A: {State 1, State 2}\n")
cat("    - Class B: {State 3, 4, 5, 6, 7}\n")
cat("  ✗ States 1 and 2 have period 2 (not aperiodic)\n")
cat("  ✓ All states are positive recurrent (both classes are closed)\n\n")

cat("However, WITHIN each class:\n")
cat("  • Class A: Not ergodic (periodic with period 2)\n")
cat("  • Class B: IS ergodic because:\n")
cat("    - Irreducible within the class\n")
cat("    - Aperiodic (has self-loops)\n")
cat("    - Positive recurrent (finite, closed class)\n\n")

# Compute higher powers to show convergence
cat("=========================================\n")
cat("NUMERICAL CONVERGENCE\n")
cat("=========================================\n\n")

# Show convergence for Class B
cat("Convergence within Class B (starting from State 3):\n")
initial_B <- c(1, 0, 0, 0, 0)  # Start at State 3
names(initial_B) <- states[3:7]

for(n in c(1, 5, 10, 20, 50)) {
  P_B_power <- P_B %^% n
  dist_n <- initial_B %*% P_B_power
  cat(sprintf("n = %3d: (%.4f, %.4f, %.4f, %.4f, %.4f)\n", 
              n, dist_n[1], dist_n[2], dist_n[3], dist_n[4], dist_n[5]))
}

cat("\nStationary distribution: (", 
    round(pi_B[1], 4), ",", round(pi_B[2], 4), ",", 
    round(pi_B[3], 4), ",", round(pi_B[4], 4), ",", 
    round(pi_B[5], 4), ")\n")

# Visual representation
par(mfrow = c(2, 2), mar = c(4, 4, 3, 2))

# Plot stationary distributions
barplot(pi_A, 
        main = "Class A Stationary Distribution",
        ylab = "Probability", ylim = c(0, 0.6),
        col = "lightblue", cex.names = 0.8)

barplot(pi_B, 
        main = "Class B Stationary Distribution",
        ylab = "Probability", ylim = c(0, max(pi_B) + 0.05),
        col = "lightgreen", cex.names = 0.8)

# Show convergence for Class B
n_values <- c(1, 2, 5, 10, 20, 50)
convergence_data <- matrix(0, nrow = length(n_values), ncol = 5)
initial_state <- 3  # Start at State 3

for(i in 1:length(n_values)) {
  P_B_power <- P_B %^% n_values[i]
  convergence_data[i, ] <- initial_B %*% P_B_power
}

matplot(n_values, convergence_data, type = "b", pch = 1:5, lty = 1:5,
        xlab = "Number of Steps (n)", ylab = "Probability",
        main = "Convergence to Stationary Distribution\n(Starting from State 3)",
        ylim = c(0, 0.5))
abline(h = pi_B, lty = 2, col = "gray")
legend("topright", legend = states[3:7], col = 1:5, pch = 1:5, lty = 1:5, cex = 0.7)

# Show periodicity in Class A
P_A_power <- P_A
period_demo <- matrix(0, nrow = 10, ncol = 2)
for(n in 1:10) {
  P_A_power <- P_A_power %*% P_A
  period_demo[n, ] <- P_A_power[1, ]
}

plot(1:10, period_demo[,1], type = "b", col = "blue", pch = 19,
     xlab = "Number of Steps", ylab = "Probability",
     ylim = c(0, 1), main = "Periodic Behavior in Class A\n(No Convergence)")
lines(1:10, period_demo[,2], type = "b", col = "red", pch = 19)
legend("topright", legend = c("State 1", "State 2"), col = c("blue", "red"), pch = 19)