############################################################
# SAMPLING – 2 : CLUSTER SAMPLING
# Estimation of Population Mean
# Required Number of Clusters
# Cost & Time Consideration
# Design of Experiment Plot
############################################################

# -------------------------------
# INPUT DATA
# -------------------------------

# Total number of clusters in population
M <- 30

# Average number of elements per cluster
Nh <- 40

# Between-cluster standard deviation
S_c <- 15

# Cost of surveying one cluster
cost_cluster <- 50

# Time required to survey one cluster
time_cluster <- 3

# Sampling bias / allowable error
d <- 2

# -------------------------------
# BASIC CALCULATIONS
# -------------------------------

# Combined cost-time factor
cost_time <- cost_cluster * time_cluster

# -------------------------------
# REQUIRED NUMBER OF CLUSTERS
# -------------------------------
# Variance of cluster mean:
# Var(ȳ) = (1 - m/M) * S_c^2 / m
# Ignoring FPC for planning stage

m_required <- (S_c^2 * cost_time) / d^2

# Ensure m does not exceed population clusters
m_required <- min(m_required, M)

# -------------------------------
# OUTPUT RESULTS
# -------------------------------

cat("========================================\n")
cat("CLUSTER SAMPLING RESULTS\n")
cat("========================================\n")

cat("Total Clusters in Population:", M, "\n")
cat("Required Number of Clusters (m):", ceiling(m_required), "\n")
cat("Sampling Bias (Allowable Error):", d, "\n")
cat("Cost per Cluster:", cost_cluster, "\n")
cat("Time per Cluster:", time_cluster, "\n")
cat("Total Survey Cost:",
    ceiling(m_required) * cost_cluster, "\n")
cat("Total Survey Time:",
    ceiling(m_required) * time_cluster, "\n")

# -------------------------------
# SUMMARY TABLE
# -------------------------------

summary_table <- data.frame(
  Parameter = c("Total Clusters", "Selected Clusters",
                "Cost per Cluster", "Time per Cluster",
                "Allowable Error"),
  Value = c(M, ceiling(m_required),
            cost_cluster, time_cluster, d)
)

cat("\n========================================\n")
cat("SUMMARY TABLE\n")
cat("========================================\n")
print(summary_table)

# -------------------------------
# DESIGN OF EXPERIMENT (PLOT)
# -------------------------------

cluster_status <- c(
  rep("Selected", ceiling(m_required)),
  rep("Not Selected", M - ceiling(m_required))
)

barplot(
  table(cluster_status),
  col = c("steelblue", "lightgray"),
  main = "Experimental Design: Cluster Selection",
  ylab = "Number of Clusters",
  border = "black"
)

legend(
  "topright",
  legend = c("Selected Clusters", "Not Selected Clusters"),
  fill = c("steelblue", "lightgray"),
  border = "black"
)
