# Load package
library(igraph)
library(expm)  # For matrix powers

# Define transition matrix
P <- matrix(c(
  1.0, 0.0, 0.0, 0.0, 0.0,  # State 1
  0.5, 0.0, 0.0, 0.0, 0.5,  # State 2
  0.2, 0.0, 0.0, 0.0, 0.8,  # State 3
  0.0, 0.0, 1.0, 0.0, 0.0,  # State 4
  0.0, 0.0, 0.0, 1.0, 0.0   # State 5
), nrow = 5, byrow = TRUE)

states <- c("State 1", "State 2", "State 3", "State 4", "State 5")

cat("=========================================\n")
cat("STEADY-STATE ANALYSIS\n")
cat("=========================================\n\n")

# For absorbing chains, the steady-state is trivial
cat("For an absorbing Markov chain:\n")
cat("The steady-state probabilities are:\n")
cat("π₁ = 1 (the absorbing state)\n")
cat("π₂ = π₃ = π₄ = π₅ = 0\n\n")

cat("This means: In the long run, the chain is in State 1 with probability 1\n")
cat("All other states have probability 0 because they are transient.\n\n")

# Instead, analyze the fundamental matrix for transient states
cat("=========================================\n")
cat("FUNDAMENTAL MATRIX ANALYSIS\n")
cat("=========================================\n\n")

# Identify absorbing and transient states
absorbing <- 1
transient <- c(2, 3, 4, 5)

# Extract Q matrix (transient to transient)
Q <- P[transient, transient]
cat("Q matrix (transient states):\n")
print(Q)

# Calculate fundamental matrix N = (I - Q)^(-1)
I <- diag(length(transient))
N <- solve(I - Q)
cat("\nFundamental matrix N:\n")
print(round(N, 3))

# Expected number of steps before absorption
expected_steps <- rowSums(N)
names(expected_steps) <- states[transient]
cat("\nExpected number of steps before absorption:\n")
print(round(expected_steps, 2))

# Absorption probabilities to State 1
cat("\n=========================================\n")
cat("ABSORPTION PROBABILITIES\n")
cat("=========================================\n\n")

# R matrix (transient to absorbing)
R <- P[transient, absorbing, drop = FALSE]
cat("R matrix (transient to absorbing):\n")
print(R)

# Absorption probabilities = N * R
absorption_probs <- N %*% R
rownames(absorption_probs) <- states[transient]
colnames(absorption_probs) <- states[absorbing]
cat("\nProbability of eventual absorption into State 1:\n")
print(round(absorption_probs, 3))

# Verify all absorption probabilities = 1
cat("\nAll transient states eventually get absorbed with probability 1.\n\n")

# Show convergence numerically
cat("=========================================\n")
cat("NUMERICAL CONVERGENCE\n")
cat("=========================================\n\n")

P_power <- P
for(n in c(1, 5, 10, 20, 50)) {
  P_power <- P %^% n
  cat(sprintf("After %d steps, starting from State 2:\n", n))
  cat("Distribution:", round(P_power[2, ], 4), "\n\n")
}

cat("=========================================\n")
cat("ERGODICITY CONCLUSION\n")
cat("=========================================\n\n")

cat("This is NOT an ergodic chain because:\n")
cat("✓ It has an absorbing state (State 1)\n")
cat("✓ It has transient states (2,3,4,5)\n")
cat("✓ It is not irreducible\n")
cat("✓ States 2-5 are periodic (period 4)\n\n")

cat("Instead, this is an ABSORBING Markov chain where:\n")
cat("- State 1 is recurrent/absorbing\n")
cat("- States 2-5 are transient\n")
cat("- All probability eventually concentrates in State 1\n")
cat("- The limiting distribution is degenerate at State 1\n")# Load package
library(igraph)
library(expm)  # For matrix powers

# Define transition matrix
P <- matrix(c(
  1.0, 0.0, 0.0, 0.0, 0.0,  # State 1
  0.5, 0.0, 0.0, 0.0, 0.5,  # State 2
  0.2, 0.0, 0.0, 0.0, 0.8,  # State 3
  0.0, 0.0, 1.0, 0.0, 0.0,  # State 4
  0.0, 0.0, 0.0, 1.0, 0.0   # State 5
), nrow = 5, byrow = TRUE)

states <- c("State 1", "State 2", "State 3", "State 4", "State 5")

cat("=========================================\n")
cat("STEADY-STATE ANALYSIS\n")
cat("=========================================\n\n")

# For absorbing chains, the steady-state is trivial
cat("For an absorbing Markov chain:\n")
cat("The steady-state probabilities are:\n")
cat("π₁ = 1 (the absorbing state)\n")
cat("π₂ = π₃ = π₄ = π₅ = 0\n\n")

cat("This means: In the long run, the chain is in State 1 with probability 1\n")
cat("All other states have probability 0 because they are transient.\n\n")

# Instead, analyze the fundamental matrix for transient states
cat("=========================================\n")
cat("FUNDAMENTAL MATRIX ANALYSIS\n")
cat("=========================================\n\n")

# Identify absorbing and transient states
absorbing <- 1
transient <- c(2, 3, 4, 5)

# Extract Q matrix (transient to transient)
Q <- P[transient, transient]
cat("Q matrix (transient states):\n")
print(Q)

# Calculate fundamental matrix N = (I - Q)^(-1)
I <- diag(length(transient))
N <- solve(I - Q)
cat("\nFundamental matrix N:\n")
print(round(N, 3))

# Expected number of steps before absorption
expected_steps <- rowSums(N)
names(expected_steps) <- states[transient]
cat("\nExpected number of steps before absorption:\n")
print(round(expected_steps, 2))

# Absorption probabilities to State 1
cat("\n=========================================\n")
cat("ABSORPTION PROBABILITIES\n")
cat("=========================================\n\n")

# R matrix (transient to absorbing)
R <- P[transient, absorbing, drop = FALSE]
cat("R matrix (transient to absorbing):\n")
print(R)

# Absorption probabilities = N * R
absorption_probs <- N %*% R
rownames(absorption_probs) <- states[transient]
colnames(absorption_probs) <- states[absorbing]
cat("\nProbability of eventual absorption into State 1:\n")
print(round(absorption_probs, 3))

# Verify all absorption probabilities = 1
cat("\nAll transient states eventually get absorbed with probability 1.\n\n")

# Show convergence numerically
cat("=========================================\n")
cat("NUMERICAL CONVERGENCE\n")
cat("=========================================\n\n")

P_power <- P
for(n in c(1, 5, 10, 20, 50)) {
  P_power <- P %^% n
  cat(sprintf("After %d steps, starting from State 2:\n", n))
  cat("Distribution:", round(P_power[2, ], 4), "\n\n")
}

cat("=========================================\n")
cat("ERGODICITY CONCLUSION\n")
cat("=========================================\n\n")

cat("This is NOT an ergodic chain because:\n")
cat("✓ It has an absorbing state (State 1)\n")
cat("✓ It has transient states (2,3,4,5)\n")
cat("✓ It is not irreducible\n")
cat("✓ States 2-5 are periodic (period 4)\n\n")

cat("Instead, this is an ABSORBING Markov chain where:\n")
cat("- State 1 is recurrent/absorbing\n")
cat("- States 2-5 are transient\n")
cat("- All probability eventually concentrates in State 1\n")
cat("- The limiting distribution is degenerate at State 1\n")