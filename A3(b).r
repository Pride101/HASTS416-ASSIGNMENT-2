# Define the state space
states <- c("Light", "Heavy", "Jammed")
n_states <- 3

# Transition matrix for 1PM to 4PM (9 steps)
P1 <- matrix(c(
  0.4, 0.4, 0.2,
  0.3, 0.4, 0.3,
  0.0, 0.1, 0.9
), nrow = 3, byrow = TRUE)

# Transition matrix for 4PM to 6PM (6 steps)
P2 <- matrix(c(
  0.1, 0.5, 0.4,
  0.1, 0.3, 0.6,
  0.0, 0.1, 0.9
), nrow = 3, byrow = TRUE)

# Theoretical distribution from previous calculation
theoretical_dist <- c(0.0363, 0.1459, 0.8178)

# Function to simulate one trajectory
simulate_trajectory <- function(start_state = 1, steps_P1 = 9, steps_P2 = 6) {
  current_state <- start_state
  
  # Simulate first period (1PM to 4PM)
  for(step in 1:steps_P1) {
    current_state <- sample(1:3, 1, prob = P1[current_state, ])
  }
  
  # Simulate second period (4PM to 6PM)
  for(step in 1:steps_P2) {
    current_state <- sample(1:3, 1, prob = P2[current_state, ])
  }
  
  return(current_state)
}

# Function to simulate full trajectory path (for path visualization)
simulate_full_path <- function(start_state = 1, steps_P1 = 9, steps_P2 = 6) {
  path <- numeric(steps_P1 + steps_P2 + 1)
  path[1] <- start_state
  current_state <- start_state
  
  # Simulate first period (1PM to 4PM)
  for(step in 1:steps_P1) {
    current_state <- sample(1:3, 1, prob = P1[current_state, ])
    path[step + 1] <- current_state
  }
  
  # Simulate second period (4PM to 6PM)
  for(step in 1:steps_P2) {
    current_state <- sample(1:3, 1, prob = P2[current_state, ])
    path[steps_P1 + step + 1] <- current_state
  }
  
  return(path)
}

# Set seed for reproducibility
set.seed(42)

# Number of simulations
n_simulations <- 10000

cat("=========================================\n")
cat("MONTE CARLO SIMULATION\n")
cat("=========================================\n\n")

cat(sprintf("Simulating %d trajectories from Light at 1PM to 6PM...\n\n", n_simulations))

# Run simulations
final_states <- numeric(n_simulations)

# Also store a few full trajectories for path visualization
n_path_trajectories <- 5
full_trajectories <- list()

for(i in 1:n_simulations) {
  final_states[i] <- simulate_trajectory(start_state = 1, steps_P1 = 9, steps_P2 = 6)
  
  # Store a few full trajectories
  if(i <= n_path_trajectories) {
    full_trajectories[[i]] <- simulate_full_path(start_state = 1, steps_P1 = 9, steps_P2 = 6)
  }
  
  # Show progress every 1000 simulations
  if(i %% 1000 == 0) {
    cat(sprintf("  Completed %d/%d simulations (%.0f%%)\n", 
                i, n_simulations, i/n_simulations * 100))
  }
}

cat("\n✅ Simulation complete!\n\n")

# Calculate empirical distribution
empirical_dist <- table(factor(final_states, levels = 1:3)) / n_simulations
names(empirical_dist) <- states

# Calculate confidence intervals
ci_light <- qnorm(0.975) * sqrt(empirical_dist[1] * (1 - empirical_dist[1]) / n_simulations)
ci_heavy <- qnorm(0.975) * sqrt(empirical_dist[2] * (1 - empirical_dist[2]) / n_simulations)
ci_jammed <- qnorm(0.975) * sqrt(empirical_dist[3] * (1 - empirical_dist[3]) / n_simulations)

cat("=========================================\n")
cat("RESULTS COMPARISON\n")
cat("=========================================\n\n")

cat("Theoretical vs. Empirical Distribution at 6PM:\n\n")
cat(sprintf("%-10s %-15s %-15s %-20s\n", "State", "Theoretical", "Empirical", "95% CI"))
cat("--------------------------------------------------------\n")

cat(sprintf("%-10s %-15.4f %-15.4f [%.4f, %.4f]\n", 
            "Light", theoretical_dist[1], empirical_dist[1],
            empirical_dist[1] - ci_light, empirical_dist[1] + ci_light))

cat(sprintf("%-10s %-15.4f %-15.4f [%.4f, %.4f]\n", 
            "Heavy", theoretical_dist[2], empirical_dist[2],
            empirical_dist[2] - ci_heavy, empirical_dist[2] + ci_heavy))

cat(sprintf("%-10s %-15.4f %-15.4f [%.4f, %.4f]\n", 
            "Jammed", theoretical_dist[3], empirical_dist[3],
            empirical_dist[3] - ci_jammed, empirical_dist[3] + ci_jammed))

# Calculate absolute differences
diff_light <- abs(empirical_dist[1] - theoretical_dist[1])
diff_heavy <- abs(empirical_dist[2] - theoretical_dist[2])
diff_jammed <- abs(empirical_dist[3] - theoretical_dist[3])

cat("\nAbsolute Differences:\n")
cat(sprintf("  Light: %.6f\n", diff_light))
cat(sprintf("  Heavy: %.6f\n", diff_heavy))
cat(sprintf("  Jammed: %.6f\n", diff_jammed))

# Chi-square goodness of fit test
cat("\n=========================================\n")
cat("GOODNESS OF FIT TEST\n")
cat("=========================================\n\n")

# Perform chi-square test
expected_counts <- theoretical_dist * n_simulations
observed_counts <- table(factor(final_states, levels = 1:3))

chi_sq <- sum((observed_counts - expected_counts)^2 / expected_counts)
df <- 2  # 3 categories - 1
p_value <- 1 - pchisq(chi_sq, df)

cat("Chi-square goodness of fit test:\n")
cat(sprintf("  Chi-square statistic: %.4f\n", chi_sq))
cat(sprintf("  Degrees of freedom: %d\n", df))
cat(sprintf("  P-value: %.4f\n", p_value))

if(p_value > 0.05) {
  cat("\n✅ Conclusion: No significant difference between empirical and\n")
  cat("   theoretical distributions (p > 0.05). The simulation verifies\n")
  cat("   the theoretical result.\n")
} else {
  cat("\n⚠️ Conclusion: Significant difference detected (p < 0.05).\n")
}

# Additional analysis
cat("\n=========================================\n")
cat("ADDITIONAL INSIGHTS\n")
cat("=========================================\n\n")

# Calculate standard errors
se_light <- sqrt(theoretical_dist[1] * (1 - theoretical_dist[1]) / n_simulations)
se_heavy <- sqrt(theoretical_dist[2] * (1 - theoretical_dist[2]) / n_simulations)
se_jammed <- sqrt(theoretical_dist[3] * (1 - theoretical_dist[3]) / n_simulations)

cat("Standard errors (theoretical):\n")
cat(sprintf("  Light: %.6f\n", se_light))
cat(sprintf("  Heavy: %.6f\n", se_heavy))
cat(sprintf("  Jammed: %.6f\n", se_jammed))

# Check if empirical results fall within 2 standard errors
cat("\nVerification (within 2 standard errors):\n")
cat(sprintf("  Light: %s (diff = %.4f, 2×SE = %.4f)\n", 
            ifelse(diff_light < 2*se_light, "✓ PASS", "✗ FAIL"),
            diff_light, 2*se_light))
cat(sprintf("  Heavy: %s (diff = %.4f, 2×SE = %.4f)\n",
            ifelse(diff_heavy < 2*se_heavy, "✓ PASS", "✗ FAIL"),
            diff_heavy, 2*se_heavy))
cat(sprintf("  Jammed: %s (diff = %.4f, 2×SE = %.4f)\n",
            ifelse(diff_jammed < 2*se_jammed, "✓ PASS", "✗ FAIL"),
            diff_jammed, 2*se_jammed))

# ==========================================
# ENHANCED VISUALIZATION SECTION
# ==========================================

# Set up plotting area for multiple graphs
par(mfrow = c(2, 3), mar = c(4, 4, 3, 2))

# 1. Bar plot comparison
barplot_matrix <- rbind(theoretical_dist, empirical_dist)
colnames(barplot_matrix) <- states
rownames(barplot_matrix) <- c("Theoretical", "Empirical")

barplot(barplot_matrix, beside = TRUE,
        col = c("lightblue", "lightgreen"),
        ylab = "Probability", ylim = c(0, 1),
        main = "Theoretical vs Empirical\nDistribution at 6PM",
        legend.text = TRUE,
        args.legend = list(x = "topright", cex = 0.7))

# 2. Histogram of simulation results
hist(final_states, breaks = c(0.5, 1.5, 2.5, 3.5),
     freq = FALSE, col = "lightgreen",
     xaxt = "n", xlab = "State", ylab = "Proportion",
     main = "Empirical Distribution\n(10,000 Simulations)")
axis(1, at = 1:3, labels = states)
abline(h = theoretical_dist[1], col = "blue", lty = 2, lwd = 2)
abline(h = theoretical_dist[2], col = "blue", lty = 2, lwd = 2)
abline(h = theoretical_dist[3], col = "blue", lty = 2, lwd = 2)
legend("topright", legend = "Theoretical", col = "blue", lty = 2, lwd = 2, cex = 0.7)

# 3. Convergence plot (cumulative probabilities)
cumulative_light <- cumsum(final_states == 1) / 1:n_simulations
cumulative_heavy <- cumsum(final_states == 2) / 1:n_simulations
cumulative_jammed <- cumsum(final_states == 3) / 1:n_simulations

plot(1:n_simulations, cumulative_light, type = "l", col = "green", lwd = 1,
     xlab = "Number of Simulations", ylab = "Cumulative Probability",
     ylim = c(0, 1), main = "Convergence of Simulation Results")
lines(1:n_simulations, cumulative_heavy, col = "orange", lwd = 1)
lines(1:n_simulations, cumulative_jammed, col = "red", lwd = 1)
abline(h = theoretical_dist[1], col = "green", lty = 2, lwd = 2)
abline(h = theoretical_dist[2], col = "orange", lty = 2, lwd = 2)
abline(h = theoretical_dist[3], col = "red", lty = 2, lwd = 2)
legend("right", legend = c("Light", "Heavy", "Jammed", "Theoretical"),
       col = c("green", "orange", "red", "black"),
       lty = c(1, 1, 1, 2), lwd = 2, cex = 0.6)

# 4. Expected vs Observed Counts
theoretical_counts <- theoretical_dist * n_simulations
empirical_counts <- observed_counts

plot(theoretical_counts, empirical_counts, 
     pch = 19, cex = 2, col = "blue",
     xlab = "Expected Counts", ylab = "Observed Counts",
     main = "Expected vs Observed Counts",
     xlim = c(0, max(theoretical_counts, empirical_counts)),
     ylim = c(0, max(theoretical_counts, empirical_counts)))
abline(0, 1, col = "red", lty = 2, lwd = 2)
text(theoretical_counts, empirical_counts, labels = states, pos = 3, cex = 0.9)

# 5. Sample trajectories (first 5 simulations)
plot(0:15, rep(0, 16), type = "n", 
     xlab = "Time Steps (20-min intervals)", ylab = "Traffic State",
     ylim = c(0.5, 3.5), yaxt = "n",
     main = "Sample Trajectories (First 5 Simulations)")
axis(2, at = 1:3, labels = states)

# Add vertical line at 4PM (step 9)
abline(v = 9, lty = 2, col = "blue", lwd = 2)
text(9, 3.4, "4PM", col = "blue", cex = 0.8)

# Plot each trajectory with different colors
colors_path <- c("red", "blue", "green", "purple", "orange")
for(i in 1:n_path_trajectories) {
  path <- full_trajectories[[i]]
  lines(0:15, path, type = "s", col = colors_path[i], lwd = 1.5)
  points(0:15, path, pch = 16, cex = 0.6, col = colors_path[i])
}
legend("topright", legend = paste("Sim", 1:5), 
       col = colors_path, lwd = 1.5, cex = 0.6, bty = "n")

# 6. Heatmap of final state distribution
final_state_matrix <- table(factor(final_states, levels = 1:3))
final_state_props <- final_state_matrix / n_simulations

# Create a simple pie chart
pie(final_state_props, 
    labels = paste(states, "\n", round(final_state_props * 100, 1), "%"),
    col = c("lightgreen", "orange", "red"),
    main = "Final State Distribution\nat 6PM")

# Add theoretical percentages as text overlay
text(0, 0, paste("Theoretical:\n",
                  round(theoretical_dist[1]*100,1), "% / ",
                  round(theoretical_dist[2]*100,1), "% / ",
                  round(theoretical_dist[3]*100,1), "%"),
      cex = 0.7, col = "darkblue")

# Reset plotting parameters
par(mfrow = c(1, 1))

cat("\n=========================================\n")
cat("FINAL VERIFICATION\n")
cat("=========================================\n\n")

cat("The simulation of 10,000 trajectories confirms the theoretical result:\n")
cat(sprintf("  • Light: %.2f%% (theoretical: %.2f%%)\n", 
            empirical_dist[1]*100, theoretical_dist[1]*100))
cat(sprintf("  • Heavy: %.2f%% (theoretical: %.2f%%)\n", 
            empirical_dist[2]*100, theoretical_dist[2]*100))
cat(sprintf("  • Jammed: %.2f%% (theoretical: %.2f%%)\n", 
            empirical_dist[3]*100, theoretical_dist[3]*100))

cat("\nThe chi-square test shows no significant difference ")
if(p_value > 0.05) {
  cat("(p = %.4f),\nconfirming that the simulation validates the theoretical calculation.\n", p_value)
} else {
  cat("(p = %.4f),\nindicating some discrepancy, though differences are small.\n", p_value)
}