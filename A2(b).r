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

states <- c("State 1", "State 2", "State 3", "State 4", 
            "State 5", "State 6", "State 7")

# Create graph for visualization
g <- graph_from_adjacency_matrix(P, mode = "directed", weighted = TRUE)

# Function to find communication classes
find_communication_classes <- function(P) {
  n <- nrow(P)
  # Create reachability matrix
  reachable <- matrix(FALSE, n, n)
  
  # Find direct reachability
  for(i in 1:n) {
    for(j in 1:n) {
      if(P[i,j] > 0) {
        reachable[i,j] <- TRUE
      }
    }
  }
  
  # Compute transitive closure (simplified)
  for(k in 1:n) {
    for(i in 1:n) {
      for(j in 1:n) {
        if(reachable[i,k] && reachable[k,j]) {
          reachable[i,j] <- TRUE
        }
      }
    }
  }
  
  # Find classes (mutually reachable states)
  classes <- list()
  visited <- rep(FALSE, n)
  
  for(i in 1:n) {
    if(!visited[i]) {
      # Find all states that communicate with i
      class_members <- which(reachable[i,] & reachable[,i])
      classes[[length(classes) + 1]] <- class_members
      visited[class_members] <- TRUE
    }
  }
  
  return(classes)
}

# Find communication classes
classes <- find_communication_classes(P)

cat("=========================================\n")
cat("COMMUNICATION CLASSES\n")
cat("=========================================\n\n")

for(i in 1:length(classes)) {
  cat(sprintf("Class %d: %s\n", i, paste(states[classes[[i]]], collapse = ", ")))
}

# Determine recurrent vs transient
# A class is recurrent if it's closed (no transitions out)
# Otherwise it's transient

cat("\n=========================================\n")
cat("RECURRENT VS TRANSIENT CLASSIFICATION\n")
cat("=========================================\n\n")

recurrent_classes <- list()
transient_classes <- list()

for(i in 1:length(classes)) {
  class_members <- classes[[i]]
  is_closed <- TRUE
  
  # Check if any transition leaves the class
  for(state in class_members) {
    for(j in 1:nrow(P)) {
      if(P[state, j] > 0 && !(j %in% class_members)) {
        is_closed <- FALSE
        break
      }
    }
    if(!is_closed) break
  }
  
  if(is_closed) {
    recurrent_classes[[length(recurrent_classes) + 1]] <- class_members
    cat(sprintf("Class {%s}: RECURRENT (closed class)\n", 
                paste(states[class_members], collapse = ", ")))
  } else {
    transient_classes[[length(transient_classes) + 1]] <- class_members
    cat(sprintf("Class {%s}: TRANSIENT (open class)\n", 
                paste(states[class_members], collapse = ", ")))
  }
}

# Calculate periods for each class
cat("\n=========================================\n")
cat("PERIODS OF CLASSES\n")
cat("=========================================\n\n")

# Function to calculate period of a state
calculate_period <- function(P, state) {
  n <- nrow(P)
  # Find all return paths lengths
  possible_lengths <- c()
  
  # Helper function for DFS to find return paths
  find_path_lengths <- function(current, start, length, visited, max_len = 20) {
    if(length > max_len) return()
    
    for(next_state in 1:n) {
      if(P[current, next_state] > 0) {
        if(next_state == start && length + 1 > 0) {
          possible_lengths <<- c(possible_lengths, length + 1)
        } else {
          find_path_lengths(next_state, start, length + 1, visited, max_len)
        }
      }
    }
  }
  
  # Find paths up to length 20
  possible_lengths <- c()
  find_path_lengths(state, state, 0, rep(FALSE, n))
  
  if(length(possible_lengths) == 0) return(0)  # No return possible
  
  # Period is GCD of all return path lengths
  period <- possible_lengths[1]
  for(len in possible_lengths) {
    period <- gcd(period, len)
  }
  return(period)
}

# GCD function
gcd <- function(a, b) {
  while(b != 0) {
    temp <- b
    b <- a %% b
    a <- temp
  }
  return(a)
}

# Calculate periods for each class
for(i in 1:length(classes)) {
  class_members <- classes[[i]]
  
  # Check if class is closed (recurrent) for period calculation
  is_closed <- TRUE
  for(state in class_members) {
    for(j in 1:nrow(P)) {
      if(P[state, j] > 0 && !(j %in% class_members)) {
        is_closed <- FALSE
        break
      }
    }
    if(!is_closed) break
  }
  
  if(is_closed && length(class_members) > 0) {
    # Calculate period for the first state (should be same for all in class)
    period_val <- calculate_period(P, class_members[1])
    cat(sprintf("Class {%s}: Period = %d\n", 
                paste(states[class_members], collapse = ", "), period_val))
    
    if(period_val == 1) {
      cat("  → Aperiodic class\n")
    } else {
      cat(sprintf("  → Periodic with period %d\n", period_val))
    }
  } else if(!is_closed) {
    cat(sprintf("Class {%s}: Transient class (period not defined)\n", 
                paste(states[class_members], collapse = ", ")))
  }
}

# Identify absorbing states
cat("\n=========================================\n")
cat("ABSORBING STATES\n")
cat("=========================================\n\n")

absorbing_states <- which(diag(P) == 1)
if(length(absorbing_states) > 0) {
  cat("Absorbing states (p(i→i) = 1):\n")
  for(state in absorbing_states) {
    cat(sprintf("  • %s\n", states[state]))
  }
} else {
  cat("No absorbing states in this chain.\n")
}

# Identify reflecting states (states that only return to themselves or specific states)
cat("\n=========================================\n")
cat("REFLECTING STATES\n")
cat("=========================================\n\n")

cat("Reflecting states are states that cannot leave a closed class.\n")
cat("In this chain, reflecting behavior occurs in:\n\n")

for(i in 1:length(recurrent_classes)) {
  class_members <- recurrent_classes[[i]]
  if(length(class_members) == 1 && P[class_members[1], class_members[1]] == 1) {
    cat(sprintf("  • %s is a reflecting barrier (absorbing)\n", states[class_members[1]]))
  } else if(length(class_members) == 2 && 
            P[class_members[1], class_members[2]] == 1 && 
            P[class_members[2], class_members[1]] == 1) {
    cat(sprintf("  • {%s, %s} form a reflecting 2-cycle\n", 
                states[class_members[1]], states[class_members[2]]))
  } else {
    cat(sprintf("  • Class {%s} is a reflecting set of states\n", 
                paste(states[class_members], collapse = ", ")))
  }
}

# Summary visualization
cat("\n=========================================\n")
cat("SUMMARY\n")
cat("=========================================\n\n")

cat("Recurrent Classes:\n")
for(i in 1:length(recurrent_classes)) {
  cat(sprintf("  • %s\n", paste(states[recurrent_classes[[i]]], collapse = ", ")))
}

cat("\nTransient Classes:\n")
for(i in 1:length(transient_classes)) {
  cat(sprintf("  • %s\n", paste(states[transient_classes[[i]]], collapse = ", ")))
}

# Create a visual representation
par(mfrow = c(1, 1), mar = c(2, 2, 3, 2))

# Color states by class type
vertex_colors <- rep("lightgray", 7)
for(class in recurrent_classes) {
  vertex_colors[class] <- "lightgreen"  # Recurrent classes in green
}
for(class in transient_classes) {
  vertex_colors[class] <- "lightcoral"  # Transient classes in red
}

# Highlight absorbing states
vertex_colors[absorbing_states] <- "gold"

# Create graph for visualization
g_viz <- graph_from_adjacency_matrix(P, mode = "directed", weighted = TRUE)
V(g_viz)$name <- states
V(g_viz)$color <- vertex_colors

# Layout
layout_matrix <- matrix(c(
  0, 2,    # State 1
  2, 2,    # State 2
  0, 0,    # State 3
  -2, 0,   # State 4
  -1, -2,  # State 5
  1, -2,   # State 6
  2, -1    # State 7
), ncol = 2, byrow = TRUE)

plot(g_viz,
     layout = layout_matrix,
     edge.arrow.size = 0.4,
     vertex.size = 40,
     vertex.color = V(g_viz)$color,
     vertex.label.cex = 0.9,
     edge.label = round(E(g_viz)$weight, 2),
     edge.label.cex = 0.6,
     edge.curved = 0.2,
     main = "Markov Chain Classification\n(Green: Recurrent, Red: Transient, Gold: Absorbing)")

legend("bottomleft",
       legend = c("Recurrent Class", "Transient Class", "Absorbing State"),
       fill = c("lightgreen", "lightcoral", "gold"),
       bty = "n",
       cex = 0.8)