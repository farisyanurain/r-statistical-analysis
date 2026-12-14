
{
  # Given values
  p <- 0.97
  q <- 1 - p
  n <- 100
  
  # Calculations
  mean_phat <- p
  sd_phat   <- sqrt((p * q) / n)
  np_val    <- n * p
  nq_val    <- n * q
  z_score   <- (0.9462 - mean_phat) / sd_phat
  prob_val  <- pnorm(0.9462, mean = mean_phat, sd = sd_phat)
  
  # Neat Console Output
 
  cat(sprintf("%-34s | %18s\n", "Parameter / Metric", "Value"))
  cat("-----------------------------------+------------------------\n")
  cat(sprintf("%-34s | %18.2f\n", "Population Proportion (p)", p))
  cat(sprintf("%-34s | %18.2f\n", "Complement (q = 1 - p)", q))
  cat(sprintf("%-34s | %18.0f\n", "Sample Size (n)", n))
  cat("-----------------------------------+------------------------\n")
  cat(sprintf("%-34s | %18.4f\n", "Mean of Sample Proportion", mean_phat))
  cat(sprintf("%-34s | %18.4f\n", "Standard Deviation (SE)", sd_phat))
  cat(sprintf("%-34s | %18.0f (Pass >= 5)\n", "Condition Check (np)", np_val))
  cat(sprintf("%-34s | %18.0f (Fail < 5)\n", "Condition Check (nq)", nq_val))
  cat(sprintf("%-34s | %18.4f\n", "Z-Score (at p_hat = 0.9462)", z_score))
  cat(sprintf("%-34s | %18.4f (%.2f%%)\n", "Probability P(p_hat < 0.9462)", prob_val, prob_val * 100))
  cat("-----------------------------------+------------------------\n")
  cat("Conclusion: Because nq = 3 (< 5), the sampling distribution\n")
  cat("is NOT approximately normal. Using normal approximation,\n")
  cat("the probability is 0.0812 (8.12%).\n")
  cat("============================================================\n\n")
  
  # Plots (1 row, 2 columns)
  par(mfrow = c(1, 2), mar = c(4.5, 4.2, 3.5, 1.5))
  
  # Left Plot: Sample Proportion Normal Curve
  x_vals <- seq(0.91, 1.02, length.out = 400)
  y_vals <- dnorm(x_vals, mean = mean_phat, sd = sd_phat)
  
  plot(x_vals, y_vals, type = "l", lwd = 2.5, col = "#4f46e5",
       main = "Sample Proportion Distribution",
       xlab = "Sample Proportion", ylab = "Density")
  
  x_shade <- seq(0.91, 0.9462, length.out = 150)
  polygon(c(0.91, x_shade, 0.9462),
          c(0, dnorm(x_shade, mean = mean_phat, sd = sd_phat), 0),
          col = rgb(220/255, 38/255, 38/255, 0.4), border = NA)
  
  abline(v = mean_phat, col = "#4f46e5", lty = 2, lwd = 1.6)
  legend("topleft",
         legend = c("Mean = 0.97", "Probability = 0.0812"),
         col = c("#4f46e5", rgb(220/255, 38/255, 38/255, 0.4)),
         lty = c(2, NA), pch = c(NA, 15), lwd = 2, bty = "n", cex = 0.8)
  
  # Right Plot: Sample Size Condition Check (np vs nq)
  counts <- c(np_val, nq_val)
  bp <- barplot(counts, names.arg = c("np", "nq"),
                col = c("#16a34a", "#dc2626"), border = NA, ylim = c(0, 112),
                main = "Normal Condition Check (np and nq)",
                ylab = "Value")
  abline(h = 5, col = "#f59e0b", lty = 2, lwd = 2)
  text(bp, counts + 5, labels = c("97 (Pass >= 5)", "3 (Fail < 5)"), font = 2, cex = 0.85)
  
  par(mfrow = c(1, 1))
}