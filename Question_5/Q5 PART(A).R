
{
  # Given values
  mu    <- 800
  sigma <- 40
  n     <- 16
  
  # Calculations
  mean_xbar     <- mu
  se_xbar       <- sigma / sqrt(n)
  z_score       <- (775 - mean_xbar) / se_xbar
  prob_less_775 <- pnorm(775, mean = mean_xbar, sd = se_xbar)
  
  # Neat Console Output
  
  cat(sprintf("%-34s | %18s\n", "Parameter / Metric", "Value"))
  cat("-----------------------------------+------------------------\n")
  cat(sprintf("%-34s | %18.0f\n", "Population Mean (mu)", mu))
  cat(sprintf("%-34s | %18.0f\n", "Population SD (sigma)", sigma))
  cat(sprintf("%-34s | %18.0f\n", "Sample Size (n)", n))
  cat("-----------------------------------+------------------------\n")
  cat(sprintf("%-34s | %18.4f\n", "Mean of Sample Mean", mean_xbar))
  cat(sprintf("%-34s | %18.4f\n", "Standard Error", se_xbar))
  cat(sprintf("%-34s | %18.4f\n", "Z-Score (at X_bar = 775)", z_score))
  cat(sprintf("%-34s | %18.4f (%.2f%%)\n", "Probability P(X_bar < 775)", prob_less_775, prob_less_775 * 100))
  cat("-----------------------------------+------------------------\n")
  cat("Conclusion: Because P(X_bar < 775) = 0.0062 (< 0.05), getting\n")
  cat("a sample mean below 775 is very unlikely (unusual).\n")
  cat("============================================================\n\n")
  
  # Plots (1 row, 2 columns)
  par(mfrow = c(1, 2), mar = c(4.5, 4.2, 3.5, 1.5))
  
  # Left Plot: Normal Curve
  x_vals <- seq(760, 840, length.out = 400)
  y_vals <- dnorm(x_vals, mean = mean_xbar, sd = se_xbar)
  
  plot(x_vals, y_vals, type = "l", lwd = 2.5, col = "#0f766e",
       main = "Sample Mean Distribution",
       xlab = "Sample Mean", ylab = "Density")
  
  x_shade <- seq(760, 775, length.out = 150)
  polygon(c(760, x_shade, 775),
          c(0, dnorm(x_shade, mean = mean_xbar, sd = se_xbar), 0),
          col = rgb(220/255, 38/255, 38/255, 0.45), border = NA)
  
  abline(v = mean_xbar, col = "#0f766e", lty = 2, lwd = 1.6)
  abline(v = 775,       col = "#dc2626", lty = 3, lwd = 1.8)
  legend("topright",
         legend = c("Mean = 800", "Value = 775", "P(X_bar < 775) = 0.0062"),
         col = c("#0f766e", "#dc2626", rgb(220/255, 38/255, 38/255, 0.45)),
         lty = c(2, 3, NA), pch = c(NA, NA, 15), lwd = 2, bty = "n", cex = 0.8)
  
  # Right Plot: Sample Mean Histogram
  set.seed(123)
  sample_means <- replicate(10000, mean(rnorm(n, mean = mu, sd = sigma)))
  
  hist(sample_means, breaks = 30, freq = FALSE,
       col = rgb(15/255, 118/255, 110/255, 0.4), border = "white",
       xlim = c(760, 840),
       main = "Sample Mean Histogram",
       xlab = "Sample Mean", ylab = "Density")
  lines(x_vals, y_vals, col = "#d97706", lwd = 2.3)
  legend("topright", legend = c("Sample Means", "Normal Curve"),
         fill = c(rgb(15/255, 118/255, 110/255, 0.4), NA),
         lty = c(NA, 1), col = c(NA, "#d97706"), lwd = 2, bty = "n", cex = 0.8)
  
  par(mfrow = c(1, 1))
}