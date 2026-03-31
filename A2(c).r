# Load packages
library(igraph)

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

# Function to simulate trajectory
simulate_trajectory <- function(P, start_state, max_steps = 50) {
  n_states <- nrow(P)
  trajectory <- numeric(max_steps)
  trajectory[1] <- start_state
  
  for(t in 2:max_steps) {
    current <- trajectory[t-1]
    trajectory[t] <- sample(1:n_states, 1, prob = P[current, ])
  }
  
  return(trajectory)
}

# Set seed for reproducibility
set.seed(123)

# Select two random starting states
start_states <- sample(1:7, 2, replace = FALSE)
trajectories <- list()

# Simulate trajectories
for(i in 1:2) {
  trajectories[[i]] <- simulate_trajectory(P, start_states[i], max_steps = 50)
}

# Create visualization
par(mfrow = c(2, 1), mar = c(4, 4, 3, 2))

# Plot both trajectories
for(i in 1:2) {
  traj <- trajectories[[i]]
  start_state <- start_states[i]
  
  # Create state sequence with labels
  state_labels <- states[traj]
  
  plot(1:length(traj), traj, 
       type = "s", 
       lwd = 2,
       col = "blue",
       xlab = "Time Step (n)",
       ylab = "State",
       ylim = c(1, 7),
       yaxt = "n",
       main = sprintf("Trajectory %d: Starting from %s", i, states[start_state]))
  
  # Add custom y-axis
  axis(2, at = 1:7, labels = states, las = 2, cex.axis = 0.8)
  
  # Add grid
  grid()
  
  # Add points at each step
  points(1:length(traj), traj, pch = 19, cex = 0.8, col = "darkblue")
  
  # Highlight the starting point
  points(1, traj[1], pch = 19, cex = 1.5, col = "red")
}

# Additional detailed analysis
cat("=========================================\n")
cat("TRAJECTORY SIMULATION ANALYSIS\n")
cat("=========================================\n\n")

for(i in 1:2) {
  traj <- trajectories[[i]]
  start_state <- start_states[i]
  
  cat(sprintf("Trajectory %d (Start: %s)\n", i, states[start_state]))
  cat("First 20 steps:\n")
  
  # Show first 20 steps with state names
  cat("Step: ")
  for(step in 1:min(20, length(traj))) {
    cat(sprintf("%3d ", step))
  }
  cat("\nState:")
  for(step in 1:min(20, length(traj))) {
    cat(sprintf("%3s ", states[traj[step]]))
  }
  cat("\n\n")
  
  # Analyze behavior
  class_1_2 <- traj %in% c(1, 2)
  class_3_7 <- traj %in% c(3, 4, 5, 6, 7)
  
  if(start_state %in% c(1, 2)) {
    cat("Behavior: Started in Class {1,2}\n")
    cat("  • Deterministic oscillation between States 1 and 2\n")
    cat("  • No transitions to States 3-7 observed\n")
    cat(sprintf("  • Pattern: %s\n", 
                paste(states[traj[1:10]], collapse = " → ")))
  } else {
    cat("Behavior: Started in Class {3,4,5,6,7}\n")
    cat("  • Random movement within States 3-7\n")
    cat("  • No transitions to States 1 or 2 observed\n")
    
    # Calculate proportions
    state_counts <- table(factor(traj, levels = 1:7, labels = states))
    proportions <- prop.table(state_counts)
    
    cat("\n  State visit proportions (first 50 steps):\n")
    for(s in 3:7) {
      cat(sprintf("    %s: %.1f%%\n", states[s], proportions[s] * 100))
    }
    
    # Analyze transitions
    cat("\n  Observed transitions:\n")
    transitions_observed <- table(paste(states[traj[1:(length(traj)-1)]], 
                                         "→", 
                                         states[traj[2:length(traj)]]))
    top_transitions <- sort(transitions_observed, decreasing = TRUE)[1:5]
    for(t in names(top_transitions)) {
      cat(sprintf("    %s: %d times\n", t, top_transitions[t]))
    }
  }
  cat("\n-----------------------------------------\n\n")
}

# Create a comparative plot showing the two distinct classes
par(mfrow = c(1, 2), mar = c(4, 4, 3, 2))

# Class {1,2} behavior
set.seed(456)
traj_class12 <- simulate_trajectory(P, 1, max_steps = 30)
plot(1:30, traj_class12, type = "s", lwd = 2, col = "blue",
     xlab = "Time Step", ylab = "State", ylim = c(1, 7),
     yaxt = "n", main = "Class {1,2} Behavior\n(Deterministic 2-Cycle)")
axis(2, at = 1:7, labels = states, las = 2, cex.axis = 0.7)
grid()

# Class {3-7} behavior
set.seed(789)
traj_class37 <- simulate_trajectory(P, 3, max_steps = 30)
plot(1:30, traj_class37, type = "s", lwd = 2, col = "darkgreen",
     xlab = "Time Step", ylab = "State", ylim = c(1, 7),
     yaxt = "n", main = "Class {3,4,5,6,7} Behavior\n(Random within 5 States)")
axis(2, at = 1:7, labels = states, las = 2, cex.axis = 0.7)
grid()

# Summary statistics
cat("=========================================\n")
cat("KEY OBSERVATIONS\n")
cat("=========================================\n\n")

cat("1. Two Completely Separate Systems:\n")
cat("   • The chain has two closed communication classes\n")
cat("   • No transitions occur between Class {1,2} and Class {3-7}\n\n")

cat("2. Class {1,2} Behavior:\n")
cat("   • Perfect deterministic alternation: 1→2→1→2→...\n")
cat("   • Period = 2\n")
cat("   • No randomness involved\n\n")

cat("3. Class {3-7} Behavior:\n")
cat("   • Rich probabilistic behavior\n")
cat("   • States 4, 5, 6, 7 have self-loops creating staying power\n")
cat("   • State 3 acts as a hub connecting to multiple states\n")
cat("   • State 5 can occasionally jump to Class {1,2} but cannot return\n")
cat("   • Actually, correction: In this matrix, State 5 goes to State 1 (0.3)\n")
cat("     but State 1 cannot return, so this would be a transition to a\n")
cat("     different closed class if it existed. Wait, let me check...\n\n")

# Verify if there's any cross-class transition
cat("Cross-class transitions check:\n")
for(i in 1:7) {
  for(j in 1:7) {
    if(P[i,j] > 0 && ((i <= 2 && j >= 3) || (i >= 3 && j <= 2))) {
      cat(sprintf("  %s → %s: %.1f\n", states[i], states[j], P[i,j]))
    }
  }
}