# ============================================================
# QUESTION 8a — PART 1(a) & PART 1(b): CODE ONLY
# ============================================================

{
  library(readxl)
  
  # Load and clean leisure.xlsx
  leisure <- read_excel("C:/Users/Asus/Documents/statisticAssignments/Question8(A)/leisure.xlsx")
  
  clean_data <- na.omit(data.frame(
    Gender  = trimws(as.character(leisure[[2]])),
    Faculty = trimws(as.character(leisure[[3]])),
    Hours   = as.numeric(gsub("[^0-9.]", "", as.character(leisure[[5]]))),
    stringsAsFactors = FALSE
  ))
  
  # --- PART 1(a): DESCRIPTIVE STATISTICS ---
  cat("\n========================================================================\n")
  cat("PART 1(a): DESCRIPTIVE STATISTICS OF WEEKLY LEISURE HOURS\n")
  cat("========================================================================\n")
  cat(sprintf("%-12s %4s %9s %9s %9s %8s %8s %8s\n",
              "Gender", "n", "Mean", "Median", "SD", "Min", "Max", "IQR"))
  cat("------------------------------------------------------------------------\n")
  
  for (g in unique(clean_data$Gender)) {
    v <- clean_data$Hours[clean_data$Gender == g]
    cat(sprintf("%-12s %4d %9.4f %9.4f %9.4f %8.2f %8.2f %8.2f\n",
                g, length(v), mean(v), median(v), sd(v), min(v), max(v), IQR(v)))
  }
  cat("========================================================================\n\n")
  
  # --- PART 1(b): 3 VISUALISATIONS ---
  mean_g  <- tapply(clean_data$Hours, clean_data$Gender, mean)
  fac_tab <- tapply(clean_data$Hours, list(clean_data$Gender, clean_data$Faculty), mean)
  fac_tab[is.na(fac_tab)] <- 0
  
  par(mfrow = c(1, 3), mar = c(5.5, 4.2, 3.5, 1.2), oma = c(0, 0, 2, 0))
  
  # (i) Bar chart
  bp1 <- barplot(mean_g,
                 col = c("#1f4e78", "#d97706"), border = NA,
                 ylim = c(0, max(mean_g) * 1.25),
                 main = "(i) Average Leisure Hours",
                 xlab = "Gender", ylab = "Average Weekly Hours")
  text(bp1, mean_g + max(mean_g) * 0.05, labels = round(mean_g, 2), font = 2)
  
  # (ii) Boxplot
  boxplot(Hours ~ Gender, data = clean_data,
          col = c("#93c5fd", "#fde68a"),
          main = "(ii) Leisure Hours Spread",
          xlab = "Gender", ylab = "Weekly Leisure Hours")
  
  # (iii) Grouped bar chart
  barplot(fac_tab, beside = TRUE,
          col = c("#1f4e78", "#d97706"), border = NA,
          ylim = c(0, max(fac_tab) * 1.3),
          main = "(iii) Average by Faculty",
          xlab = "", ylab = "Average Weekly Hours", las = 2, cex.names = 0.85)
  legend("topright", legend = rownames(fac_tab),
         fill = c("#1f4e78", "#d97706"), bty = "n", cex = 0.85)
  
  mtext("Question 8a Part 1(b): UTeM Students Weekly Leisure Activity Hours",
        outer = TRUE, cex = 1.15, font = 2)
  par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))
}

