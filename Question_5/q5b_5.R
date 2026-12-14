# ============================================================
# QUESTION 5 PART B — QUESTION 5: NORMAL CONDITION CHECK
# ============================================================

{
  p <- 0.97
  q <- 1 - p
  n <- 100
  
  np_val <- n * p
  nq_val <- n * q
  
  cat("\n============================================================\n")
  cat("       QUESTION 5 PART B (5): NORMAL CONDITION CHECK        \n")
  cat("============================================================\n")
  cat(sprintf("%-34s | %18.0f (Pass >= 5)\n", "np = n * p", np_val))
  cat(sprintf("%-34s | %18.0f (Fail < 5)\n", "nq = n * q", nq_val))
  cat("-----------------------------------+------------------------\n")
  cat("Conclusion: Because nq = 3 (< 5), the sampling distribution\n")
  cat("of p_hat is NOT approximately normal.\n")
  cat("============================================================\n\n")
}