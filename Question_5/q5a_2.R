

{
  mu    <- 800
  sigma <- 40
  n     <- 16
  
  mean_xbar     <- mu
  se_xbar       <- sigma / sqrt(n)
  z_score       <- (775 - mean_xbar) / se_xbar
  prob_less_775 <- pnorm(775, mean = mean_xbar, sd = se_xbar)
  
 
  cat(sprintf("%-34s | %18.4f\n", "Mean of Sample Mean", mean_xbar))
  cat(sprintf("%-34s | %18.4f\n", "Standard Error", se_xbar))
  cat(sprintf("%-34s | %18.4f\n", "Z-Score (at 775)", z_score))
  cat(sprintf("%-34s | %18.4f (%.2f%%)\n", "Exact Probability P(X_bar < 775)",
              prob_less_775, prob_less_775 * 100))
  cat("-----------------------------------+------------------------\n")
  cat("Answer: The exact probability is 0.0062 (0.62%).\n")
  cat("============================================================\n\n")
}