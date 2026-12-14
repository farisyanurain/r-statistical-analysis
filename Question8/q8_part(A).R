# ============================================================
# QUESTION 8b — PART (a): MELAKA STATIONS (2015)
# ============================================================

# 1. Auto-load Data_Q8b_ipu-2015 if 'df' is not in Environment
if (!exists("df")) {
  library(readxl)
  # Adjust path if the file is in a subfolder
  file_path <- file.choose() # Opens a window to pick Data_Q8b_ipu-2015.xlsx
  df <- read_excel(file_path, sheet = 1)
}

# 2. Clean numeric API and extract date/month (handles both numeric YYYYMMDD and Date formats)
df$API <- suppressWarnings(as.numeric(as.character(df$API)))
if (inherits(df$Date, c("Date", "POSIXt"))) {
  df$Date_dt <- as.Date(df$Date)
} else {
  df$Date_dt <- as.Date(as.character(df$Date), format = "%Y%m%d")
}
df$Month <- as.numeric(format(df$Date_dt, "%m"))

# 3. Subset Melaka stations (trim whitespace just in case)
df$Site_Location <- trimws(as.character(df$Site_Location))
sub_br  <- subset(df, Site_Location == "SMK Bukit Rambai, Melaka")
sub_stm <- subset(df, Site_Location == "Sekolah Tinggi Melaka, Melaka")

br  <- na.omit(sub_br$API)
stm <- na.omit(sub_stm$API)

# 4. Neat Console Output Table

cat(sprintf("%-30s | %6s | %7s | %10s | %10s\n",
            "Station", "Valid", "Missing", "Mean", "Std. Dev"))
cat("-------------------------------+--------+---------+------------+------------\n")
cat(sprintf("%-30s | %6d | %7d | %10.4f | %10.4f\n",
            "SMK Bukit Rambai, Melaka", length(br), sum(is.na(sub_br$API)), mean(br), sd(br)))
cat(sprintf("%-30s | %6d | %7d | %10.4f | %10.4f\n",
            "Sekolah Tinggi Melaka, Melaka", length(stm), sum(is.na(sub_stm$API)), mean(stm), sd(stm)))
cat("====================================================================\n\n")

# 5. Create 2x2 Visualization Grid
if (dev.cur() > 1) dev.off() # Reset graphics device cleanly
par(mfrow = c(2, 2), mar = c(4.0, 4.0, 2.8, 1.2), oma = c(0, 0, 2.2, 0))

# Plot 1 (Top-Left): Monthly Mean API Grouped Bar Chart
month_names <- c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")
m_br  <- tapply(sub_br$API,  factor(sub_br$Month,  levels = 1:12), mean, na.rm = TRUE)
m_stm <- tapply(sub_stm$API, factor(sub_stm$Month, levels = 1:12), mean, na.rm = TRUE)
m_mat <- rbind(m_br, m_stm)
m_mat[is.na(m_mat)] <- 0

barplot(m_mat,
        beside = TRUE, names.arg = month_names,
        col = c("#0f766e", "#f59e0b"), border = NA,
        ylim = c(0, max(m_mat, 110) * 1.18),
        main = "Monthly Mean API Comparison (2015)",
        xlab = "Month", ylab = "Mean API", cex.names = 0.8)
abline(h = c(50, 100), col = c("#16a34a", "#dc2626"), lty = 2, lwd = 1.4)
legend("topleft",
       legend = c("SMK Bukit Rambai", "Sekolah Tinggi Melaka", "Good/Mod (50)", "Unhealthy (100)"),
       fill = c("#0f766e", "#f59e0b", NA, NA), border = c("black", "black", NA, NA),
       lty = c(NA, NA, 2, 2), col = c(NA, NA, "#16a34a", "#dc2626"),
       bty = "n", cex = 0.72)

# Plot 2 (Top-Right): Overlapping Histogram & Density Curve (Dynamic Breaks)
min_b <- floor(min(c(br, stm)) / 10) * 10
max_b <- ceiling(max(c(br, stm)) / 10) * 10
bins_seq <- seq(min_b, max_b, by = 10)

d_br  <- density(br)
d_stm <- density(stm)
max_y <- max(d_br$y, d_stm$y) * 1.25

hist(br, breaks = bins_seq, freq = FALSE,
     col = rgb(15/255, 118/255, 110/255, 0.45), border = "white",
     xlim = c(min_b, max_b), ylim = c(0, max_y),
     main = "API Distribution & Density Curve",
     xlab = "Air Pollutant Index (API)", ylab = "Density")
hist(stm, breaks = bins_seq, freq = FALSE,
     col = rgb(245/255, 158/255, 11/255, 0.45), border = "white", add = TRUE)
lines(d_br,  col = "#0f766e", lwd = 2.2)
lines(d_stm, col = "#d97706", lwd = 2.2)
abline(v = c(mean(br), mean(stm)), col = c("#0f766e", "#d97706"), lty = 2, lwd = 1.6)
legend("topright",
       legend = c("SMK Bukit Rambai", "Sekolah Tinggi Melaka", "Mean API"),
       fill = c(rgb(15/255, 118/255, 110/255, 0.45), rgb(245/255, 158/255, 11/255, 0.45), NA),
       lty = c(NA, NA, 2), col = c(NA, NA, "black"), bty = "n", cex = 0.72)

# Plot 3 (Bottom-Left): Side-by-Side Boxplot
boxplot(br, stm,
        names = c(sprintf("SMK Bukit Rambai\n(Mean=%.2f, SD=%.2f)", mean(br), sd(br)),
                  sprintf("Sekolah Tinggi Melaka\n(Mean=%.2f, SD=%.2f)", mean(stm), sd(stm))),
        col = c("#99f6e4", "#fde68a"),
        main = "API Spread & Outliers (Boxplot)",
        ylab = "Air Pollutant Index (API)", cex.axis = 0.8)
abline(h = c(50, 100), col = c("#16a34a", "#dc2626"), lty = 2, lwd = 1.4)

# Plot 4 (Bottom-Right): Air Quality Category Count Bar Chart
get_counts <- function(x) {
  table(cut(x, breaks = c(-Inf, 50, 100, 200, 300, Inf),
            labels = c("Good\n(0-50)", "Mod.\n(51-100)", "Unh.\n(101-200)", "V.Unh.\n(201-300)", "Haz.\n(301+)")))
}
cat_m <- rbind(get_counts(br), get_counts(stm))
bp_m <- barplot(cat_m, beside = TRUE, col = c("#0f766e", "#f59e0b"), border = NA,
                ylim = c(0, max(cat_m) * 1.2), main = "Days by Air Quality Status",
                ylab = "Number of Days", cex.names = 0.8)
text(bp_m, cat_m + max(cat_m) * 0.04, labels = cat_m, cex = 0.75, font = 2)
legend("topright", legend = c("SMK Bukit Rambai", "Sekolah Tinggi Melaka"),
       fill = c("#0f766e", "#f59e0b"), bty = "n", cex = 0.72)

mtext("Part (a): Melaka Stations Air Pollutant Index Analysis (2015)", outer = TRUE, cex = 1.1, font = 2)
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))