# ============================================================
# QUESTION 8b — PART (b): JOHOR STATIONS (2015)
# ============================================================



# 2. Clean numeric API and extract date/month
df$API <- as.numeric(df$API)
df$Date_dt <- as.Date(as.character(df$Date), format = "%Y%m%d")
df$Month <- as.numeric(format(df$Date_dt, "%m"))

# 3. Subset Johor stations
sub_pg2 <- subset(df, Site_Location == "Sek. Men. Pasir Gudang 2, Pasir Gudang")
sub_bp  <- subset(df, Site_Location == "SMA, Bandar Penawar, Kota Tinggi, Johor")

pg2 <- na.omit(sub_pg2$API)
bp  <- na.omit(sub_bp$API)

# 4. Print Average (Mean) and Standard Deviation

cat("Sek. Men. Pasir Gudang 2, Pasir Gudang:\n")
cat("  Valid Days (n) =", length(pg2), "| Missing =", sum(is.na(sub_pg2$API)), "\n")
cat("  Average (Mean) =", round(mean(pg2), 4), "\n")
cat("  Std. Deviation =", round(sd(pg2), 4), "\n\n")

cat("SMA, Bandar Penawar, Kota Tinggi, Johor:\n")
cat("  Valid Days (n) =", length(bp), "| Missing =", sum(is.na(sub_bp$API)), "\n")
cat("  Average (Mean) =", round(mean(bp), 4), "\n")
cat("  Std. Deviation =", round(sd(bp), 4), "\n\n")

# 5. Create 2x2 Visualization Grid for Part (b)
month_names <- c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")
par(mfrow = c(2, 2), mar = c(4.2, 4.2, 3, 1.5), oma = c(0, 0, 2, 0))

# Plot 1 (Top-Left): Monthly Mean API Grouped Bar Chart
m_pg2 <- tapply(sub_pg2$API, sub_pg2$Month, mean, na.rm = TRUE)
m_bp  <- tapply(sub_bp$API,  sub_bp$Month,  mean, na.rm = TRUE)

barplot(rbind(m_pg2, m_bp),
        beside = TRUE, names.arg = month_names,
        col = c("#4f46e5", "#059669"), border = NA, ylim = c(0, 120),
        main = "Monthly Mean API Comparison (2015)",
        xlab = "Month", ylab = "Mean API", cex.names = 0.85)
abline(h = c(50, 100), col = c("#16a34a", "#dc2626"), lty = 2, lwd = 1.4)
legend("topleft",
       legend = c("Sek. Men. Pasir Gudang 2", "SMA Bandar Penawar", "Good/Mod (50)", "Unhealthy (100)"),
       fill = c("#4f46e5", "#059669", NA, NA), border = c("black", "black", NA, NA),
       lty = c(NA, NA, 2, 2), col = c(NA, NA, "#16a34a", "#dc2626"),
       bty = "n", cex = 0.75)

# Plot 2 (Top-Right): Overlapping Histogram & Density Curve
bins_seq <- seq(15, 205, by = 10)
hist(pg2, breaks = bins_seq, freq = FALSE,
     col = rgb(79/255, 70/255, 229/255, 0.45), border = "white", ylim = c(0, 0.042),
     main = "API Distribution & Density Curve",
     xlab = "Air Pollutant Index (API)", ylab = "Density")
hist(bp, breaks = bins_seq, freq = FALSE,
     col = rgb(5/255, 150/255, 105/255, 0.45), border = "white", add = TRUE)
lines(density(pg2), col = "#4338ca", lwd = 2.2)
lines(density(bp),  col = "#047857", lwd = 2.2)
abline(v = c(mean(pg2), mean(bp)), col = c("#4338ca", "#047857"), lty = 2, lwd = 1.6)
legend("topright",
       legend = c("Sek. Men. Pasir Gudang 2", "SMA Bandar Penawar", "Mean API"),
       fill = c(rgb(79/255, 70/255, 229/255, 0.45), rgb(5/255, 150/255, 105/255, 0.45), NA),
       lty = c(NA, NA, 2), col = c(NA, NA, "black"), bty = "n", cex = 0.75)

# Plot 3 (Bottom-Left): Side-by-Side Boxplot
boxplot(pg2, bp,
        names = c("Sek. Men. Pasir Gudang 2\n(Mean=60.85, SD=22.65)",
                  "SMA Bandar Penawar\n(Mean=49.24, SD=18.85)"),
        col = c("#c7d2fe", "#a7f3d0"),
        main = "API Spread & Outliers (Boxplot)",
        ylab = "Air Pollutant Index (API)", cex.axis = 0.85)
abline(h = c(50, 100), col = c("#16a34a", "#dc2626"), lty = 2, lwd = 1.4)

# Plot 4 (Bottom-Right): Air Quality Category Count Bar Chart
get_counts <- function(x) {
  table(cut(x, breaks = c(0, 50, 100, 200, 300),
            labels = c("Good\n(0-50)", "Moderate\n(51-100)", "Unhealthy\n(101-200)", "Very Unh.\n(201-300)")))
}
cat_j <- rbind(get_counts(pg2), get_counts(bp))
bp_j <- barplot(cat_j, beside = TRUE, col = c("#4f46e5", "#059669"), border = NA,
                ylim = c(0, 260), main = "Days by Air Quality Status",
                ylab = "Number of Days", cex.names = 0.85)
text(bp_j, cat_j + 10, labels = cat_j, cex = 0.75, font = 2)
legend("topright", legend = c("Sek. Men. Pasir Gudang 2", "SMA Bandar Penawar"),
       fill = c("#4f46e5", "#059669"), bty = "n", cex = 0.75)

mtext("Part (b): Johor Stations Air Pollutant Index Analysis (2015)", outer = TRUE, cex = 1.15, font = 2)
par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))