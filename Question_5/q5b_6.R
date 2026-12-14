
{
  p         <- 0.97
  q         <- 1 - p
  n         <- 100
  mean_phat <- p
  sd_phat   <- sqrt((p * q) / n)
  
  z_low     <- (0.94 - mean_phat) / sd_phat
  z_high    <- (0.95 - mean_phat) / sd_phat
  prob_val  <- pnorm(0.95, mean = mean_phat, sd = sd_phat) -
    pnorm(0.94, mean = mean_phat, sd = sd_phat)
  
 
  cat(sprintf("%-34s | %18.4f\n", "Mean (mu_phat)", mean_phat))
  cat(sprintf("%-34s | %18.4f\n", "Standard Deviation (sd_phat)", sd_phat))
  cat(sprintf("%-34s | %18.4f\n", "Z-Score (at 0.94)", z_low))
  cat(sprintf("%-34s | %18.4f\n", "Z-Score (at 0.95)", z_high))
  cat(sprintf("%-34s | %18.4f (%.2f%%)\n", "P(0.94 < p_hat < 0.95)",
              prob_val, prob_val * 100))
  cat("-----------------------------------+------------------------\n")
  cat("Answer: P(0.94 < p_hat < 0.95) = 0.0812 (8.12%).\n")
  cat("Note: Because nq = 3 (< 5), this normal approximation should\n")
  cat("be interpreted with caution.\n")
  cat("============================================================\n\n")
}