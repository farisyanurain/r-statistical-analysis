# ============================================================
# QUESTION 8a — PARTS 2, 3(a), AND 3(b)
# ============================================================

library(readxl)

# Load and clean leisure.xlsx
leisure <- read_excel("C:/Users/Asus/Documents/statisticAssignments/Question8(A)/leisure.xlsx")

clean_data <- na.omit(data.frame(
  Gender  = trimws(as.character(leisure[[2]])),
  Faculty = trimws(as.character(leisure[[3]])),
  Hours   = as.numeric(gsub("[^0-9.]", "", as.character(leisure[[5]]))),
  stringsAsFactors = FALSE
))

# ------------------------------------------------------------
# PART 2 & PART 3(a): 95% CI & TWO-SAMPLE T-TEST (EQUAL VAR)
# ------------------------------------------------------------
res     <- t.test(Hours ~ Gender, data = clean_data, var.equal = TRUE, conf.level = 0.95)
g_names <- levels(factor(clean_data$Gender))
diff_m  <- res$estimate[1] - res$estimate[2]


cat("====================================================================\n")
cat(sprintf("%-34s | %28s\n", "Statistical Measure", "Result"))
cat("-----------------------------------+--------------------------------\n")
cat(sprintf("%-34s | %28s\n", "Comparison Order", paste(g_names[1], "-", g_names[2])))
cat(sprintf("%-34s | %28.4f\n", paste("Mean -", g_names[1]), res$estimate[1]))
cat(sprintf("%-34s | %28.4f\n", paste("Mean -", g_names[2]), res$estimate[2]))
cat(sprintf("%-34s | %28.4f\n", "Mean Difference", diff_m))
cat("-----------------------------------+--------------------------------\n")
cat(sprintf("%-34s | (%11.4f, %11.4f)\n", "Part 2  -> 95% Confidence Interval",
            res$conf.int[1], res$conf.int[2]))
cat(sprintf("%-34s | %28.4f\n", "Part 3a -> t-Statistic", res$statistic))
cat(sprintf("%-34s | %28.0f\n", "Part 3a -> Degrees of Freedom (df)", res$parameter))
cat(sprintf("%-34s | %28.4f\n", "Part 3a -> p-Value (Two-Tailed)", res$p.value))
cat("-----------------------------------+--------------------------------\n")
if (res$p.value < 0.05) {
  cat("Decision (alpha = 0.05): Reject H0 -> Significant difference.\n")
} else {
  cat("Decision (alpha = 0.05): Fail to reject H0 -> No significant difference.\n")
}
cat("====================================================================\n\n")

# ------------------------------------------------------------
# PART 3(b): SUBGROUP ANALYSIS (FACULTY x GENDER)
# ------------------------------------------------------------
sub_agg <- aggregate(Hours ~ Faculty + Gender, data = clean_data,
                     FUN = function(x) c(n = length(x), mean = mean(x), med = median(x), sd = sd(x)))
sub_tbl <- do.call(data.frame, sub_agg)
sub_tbl <- sub_tbl[order(sub_tbl$Faculty, sub_tbl$Gender), ]


cat("====================================================================\n")
cat(sprintf("%-10s | %-8s | %4s | %10s | %10s | %10s\n",
            "Faculty", "Gender", "n", "Mean", "Median", "SD"))
cat("-----------+----------+------+------------+------------+------------\n")

for (i in 1:nrow(sub_tbl)) {
  sd_str <- ifelse(is.na(sub_tbl$Hours.sd[i]), "N/A", sprintf("%10.4f", sub_tbl$Hours.sd[i]))
  cat(sprintf("%-10s | %-8s | %4.0f | %10.4f | %10.4f | %10s\n",
              sub_tbl$Faculty[i], sub_tbl$Gender[i],
              sub_tbl$Hours.n[i], sub_tbl$Hours.mean[i],
              sub_tbl$Hours.med[i], sd_str))
}
cat("====================================================================\n\n")
