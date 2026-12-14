# ============================================================
# QUESTION 8a: COMPLETE ANALYSIS (leisure.xlsx)
# ============================================================

{
  library(readxl)
  
  # 1. Load leisure.xlsx from Question8(A)
  leisure <- read_excel("C:/Users/Asus/Documents/statisticAssignments/Question8(A)/leisure.xlsx")
  
  # 2. Extract exact columns by position:
  #    Col 2 = 1. Gender | Col 3 = 2. Faculty | Col 5 = 4. Weekly Leisure Hours
  Gender  <- trimws(as.character(leisure[[2]]))
  Faculty <- trimws(as.character(leisure[[3]]))
  # Strip text like "hours" or "hrs" so "15 hours" and "48hours" become 15 and 48
  Hours   <- as.numeric(gsub("[^0-9.]", "", as.character(leisure[[5]])))
  
  clean_data <- na.omit(data.frame(
    Gender  = Gender,
    Faculty = Faculty,
    Hours   = Hours,
    stringsAsFactors = FALSE
  ))
  
  # ============================================================
  # PART 1(a): DESCRIPTIVE STATISTICS BY GENDER
  # ============================================================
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
  
  # ============================================================
  # PART 2 & PART 3(a): 95% CONFIDENCE INTERVAL & TWO-SAMPLE T-TEST
  # ============================================================
  res     <- t.test(Hours ~ Gender, data = clean_data, var.equal = TRUE, conf.level = 0.95)
  g_names <- levels(factor(clean_data$Gender))
  
  cat("\n========================================================================\n")
  cat("PART 2 & PART 3(a): 95% CI AND TWO-SAMPLE T-TEST (EQUAL VARIANCE)\n")
  cat("========================================================================\n")
  cat(sprintf("Comparison Order       : %s - %s\n", g_names[1], g_names[2]))
  cat(sprintf("Group Means            : %s = %.4f | %s = %.4f\n",
              g_names[1], res$estimate[1], g_names[2], res$estimate[2]))
  cat(sprintf("Mean Difference        : %.4f\n", res$estimate[1] - res$estimate[2]))
  cat(sprintf("Part 2  -> 95%% CI      : (%.4f, %.4f)\n", res$conf.int[1], res$conf.int[2]))
  cat(sprintf("Part 3a -> t-statistic : %.4f (df = %.0f)\n", res$statistic, res$parameter))
  cat(sprintf("Part 3a -> p-value     : %.4f\n", res$p.value))
  cat("------------------------------------------------------------------------\n")
  if (res$p.value < 0.05) {
    cat("Decision (alpha = 0.05): Reject H0 -> Significant difference between genders.\n")
  } else {
    cat("Decision (alpha = 0.05): Fail to reject H0 -> No significant difference.\n")
  }
  
  # ============================================================
  # PART 3(b): SUBGROUP ANALYSIS (FACULTY x GENDER)
  # ============================================================
  cat("\n========================================================================\n")
  cat("PART 3(b): SUBGROUP ANALYSIS BY FACULTY AND GENDER\n")
  cat("========================================================================\n")
  cat(sprintf("%-12s %-10s %4s %9s %9s %9s\n",
              "Faculty", "Gender", "n", "Mean", "Median", "SD"))
  cat("------------------------------------------------------------------------\n")
  
  sub_agg <- aggregate(Hours ~ Faculty + Gender, data = clean_data,
                       FUN = function(x) c(n = length(x), mean = mean(x), med = median(x), sd = sd(x)))
  sub_tbl <- do.call(data.frame, sub_agg)
  
  for (i in 1:nrow(sub_tbl)) {
    cat(sprintf("%-12s %-10s %4.0f %9.4f %9.4f %9.4f\n",
                sub_tbl$Faculty[i], sub_tbl$Gender[i],
                sub_tbl$Hours.n[i], sub_tbl$Hours.mean[i],
                sub_tbl$Hours.med[i], sub_tbl$Hours.sd[i]))
  }
  cat("========================================================================\n\n")
  
  # ============================================================
  # PART 1(b): ALL 3 VISUALISATIONS IN ONE GRID (1x3)
  # ============================================================
  mean_g  <- tapply(clean_data$Hours, clean_data$Gender, mean)
  fac_tab <- tapply(clean_data$Hours, list(clean_data$Gender, clean_data$Faculty), mean)
  fac_tab[is.na(fac_tab)] <- 0
  
  par(mfrow = c(1, 3), mar = c(5.5, 4.2, 3.5, 1.2), oma = c(0, 0, 2, 0))
  
  # 1(b)(i): Bar chart showing average weekly leisure hours by gender
  bp1 <- barplot(mean_g,
                 col = c("#1f4e78", "#d97706"), border = NA,
                 ylim = c(0, max(mean_g) * 1.25),
                 main = "(i) Average Leisure Hours",
                 xlab = "Gender", ylab = "Average Weekly Hours")
  text(bp1, mean_g + max(mean_g) * 0.05, labels = round(mean_g, 2), font = 2)
  
  # 1(b)(ii): Boxplot comparing weekly leisure hours by gender
  boxplot(Hours ~ Gender, data = clean_data,
          col = c("#93c5fd", "#fde68a"),
          main = "(ii) Leisure Hours Spread",
          xlab = "Gender", ylab = "Weekly Leisure Hours")
  
  # 1(b)(iii): Grouped bar chart across faculties by gender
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