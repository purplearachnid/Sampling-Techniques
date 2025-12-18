############################################################
# SAMPLING – 2 : STRATIFIED SAMPLING
# Estimation of Population Mean
# Proportional, Neyman & Optimum Allocation
############################################################

# -------------------------------
# INPUT DATA
# -------------------------------

# Number of strata
H <- 3

# Population sizes in strata
Nh <- c(500, 300, 200)

# Standard deviation in each stratum
Sh <- c(10, 15, 20)

# Cost per unit in each stratum
ch <- c(1, 2, 3)

# Desired margin of error (sampling bias / precision)
d <- 2

# -------------------------------
# BASIC CALCULATIONS
# -------------------------------

# Total population size
N <- sum(Nh)

# Stratum weights
Wh <- Nh / N

# -------------------------------
# 1. PROPORTIONAL ALLOCATION
# -------------------------------

# Required total sample size
n_prop <- (sum(Wh * Sh))^2 / d^2

# Allocation to strata
nh_prop <- n_prop * Wh

# -------------------------------
# 2. NEYMAN ALLOCATION
# -------------------------------

# Required total sample size
n_neyman <- (sum(Wh * Sh))^2 / d^2

# Allocation to strata
nh_neyman <- n_neyman * (Nh * Sh) / sum(Nh * Sh)

# -------------------------------
# 3. OPTIMUM (COST-BASED) ALLOCATION
# -------------------------------

# Required total sample size
n_opt <- (sum(Wh * Sh / sqrt(ch)))^2 / d^2

# Allocation to strata
nh_opt <- n_opt * (Nh * Sh / sqrt(ch)) / sum(Nh * Sh / sqrt(ch))

# -------------------------------
# OUTPUT RESULTS
# -------------------------------

cat("========================================\n")
cat("STRATIFIED SAMPLING RESULTS\n")
cat("========================================\n")

cat("\nPROPORTIONAL ALLOCATION\n")
cat("Total Sample Size:", ceiling(n_prop), "\n")
print(ceiling(nh_prop))

cat("\nNEYMAN ALLOCATION\n")
cat("Total Sample Size:", ceiling(n_neyman), "\n")
print(ceiling(nh_neyman))

cat("\nOPTIMUM (COST-BASED) ALLOCATION\n")
cat("Total Sample Size:", ceiling(n_opt), "\n")
print(ceiling(nh_opt))

# -------------------------------
# SUMMARY TABLE
# -------------------------------

summary_table <- data.frame(
  Stratum = 1:H,
  Population_Size = Nh,
  Std_Deviation = Sh,
  Cost_per_Unit = ch,
  Proportional_nh = ceiling(nh_prop),
  Neyman_nh = ceiling(nh_neyman),
  Optimum_nh = ceiling(nh_opt)
)

cat("\n========================================\n")
cat("SUMMARY TABLE\n")
cat("========================================\n")
print(summary_table)
