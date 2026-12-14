# ============================================================
# QUESTION 5 PART B — QUESTION 4: p, MEAN, AND SD OF p_hat
# ============================================================

{
  # 3% defective -> good proportion p = 1 - 0.03
  p_defective <- 0.03
  p           <- 1 - p_defective
  q           <- 1 - p
  n           <- 100
  
  # Sampling distribution mean and standard deviation
  mean_phat <- p
  sd_phat   <- sqrt((p * q) / n)
  
  cat("\n============================================================\n")
  cat("     QUESTION 5 PART B (4): POPULATION & SAMPLING STATS     \n")
  cat("============================================================\n")
  cat(sprintf("%-36s | %16.4f\n", "Population Proportion Good (p)", p))
  cat(sprintf("%-36s | %16.4f\n", "Mean of Sample Proportion (mu_phat)", mean_phat))
  cat(sprintf("%-36s | %16.4f\n", "Standard Deviation (sd_phat)", sd_phat))
  cat("============================================================\n\n")
}