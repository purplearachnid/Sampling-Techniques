############################################################
# SAMPLING – 2 : SUBGROUP SAMPLING
# Estimation of Population Mean
# Optimum Allocation considering Cost & Time
# Experimental Design Plot
############################################################

# -------------------------------
# INPUT DATA
# -------------------------------

# Number of subgroups
H <- 4

# Population sizes in each subgroup
Nh <- c(400, 300, 200, 100)

# Standard deviation in each subgroup
Sh <- c(12, 18, 10, 20)

# Cost per unit survey in each subgroup
ch <- c(2, 3, 1, 4)

# Time per unit survey in each subgroup
th <- c(1, 2, 1.5, 3)

# Sampling bias / allowable error
d <- 2

# -------------------------------
# BASIC CALCULATIONS
# -------------------------------

# Total population
N <- sum(Nh)

# Subgroup weights
Wh <- Nh / N

# Combined cost-time factor
cost_time <- ch * th

# -------------------------------
# REQUIRED SAMPLE SIZE
# (Optimum Allocation with Cost & Time)
# -------------------------------

n_opt <- (sum(Wh * Sh / sqrt(cost_time)))^2 / d^2

# Subgroup-wise allocation
nh_opt <- n_opt * (Nh * Sh / sqrt(cost_time)) /
  sum(Nh * Sh / sqrt(cost_time))

# -------------------------------
# OUTPUT RESULTS
# -------------------------------

cat("========================================\n")
cat("SUBGROUP SAMPLING RESULTS\n")
cat("========================================\n")

cat("\nTotal Required Sample Size:", ceiling(n_opt), "\n")
cat("\nSample Allocation to Subgroups:\n")
print(ceiling(nh_opt))

# -------------------------------
# SUMMARY TABLE
# -------------------------------

summary_table <- data.frame(
  Subgroup = 1:H,
  Population_Size = Nh,
  Std_Deviation = Sh,
  Cost = ch,
  Time = th,
  Cost_Time_Factor = cost_time,
  Sample_Size_nh = ceiling(nh_opt)
)

cat("\n========================================\n")
cat("SUMMARY TABLE\n")
cat("========================================\n")
print(summary_table)

# -------------------------------
# DESIGN OF EXPERIMENT (PLOT)
# -------------------------------

barplot(
  ceiling(nh_opt),
  names.arg = paste("Group", 1:H),
  col = "skyblue",
  main = "Experimental Design: Sample Allocation Across Subgroups",
  xlab = "Subgroups",
  ylab = "Allocated Sample Size",
  border = "black"
)

# Add population size reference line
abline(h = mean(Nh), col = "red", lwd = 2, lty = 2)

legend(
  "topright",
  legend = c("Sample Allocation", "Avg Population Size"),
  fill = c("skyblue", NA),
  border = c("black", NA),
  lty = c(NA, 2),
  col = c("black", "red")
)
