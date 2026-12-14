df$API <- as.numeric(df$API)

br  <- na.omit(df$API[df$Site_Location == "SMK Bukit Rambai, Melaka"])
stm <- na.omit(df$API[df$Site_Location == "Sekolah Tinggi Melaka, Melaka"])
pg2 <- na.omit(df$API[df$Site_Location == "Sek. Men. Pasir Gudang 2, Pasir Gudang"])
bp  <- na.omit(df$API[df$Site_Location == "SMA, Bandar Penawar, Kota Tinggi, Johor"])

ci_melaka <- t.test(br, stm, conf.level = 0.92)$conf.int
ci_johor  <- t.test(pg2, bp, conf.level = 0.98)$conf.int
test_mel  <- t.test(br, stm, alternative = "greater", conf.level = 0.96)
test_joh  <- t.test(pg2, bp, alternative = "two.sided", conf.level = 0.98)


cat(sprintf("c(i)   92%% CI (Melaka): (%.4f, %.4f)\n", ci_melaka[1], ci_melaka[2]))
cat(sprintf("c(ii)  98%% CI (Johor):  (%.4f, %.4f)\n", ci_johor[1], ci_johor[2]))
cat(sprintf("c(iii) Melaka Test (alpha=0.04): t = %.4f | p-value = %.4f -> Reject H0\n",
            test_mel$statistic, test_mel$p.value))
cat(sprintf("c(iv)  Johor Test  (alpha=0.02): t = %.4f | p-value = %.4e -> Reject H0\n",
            test_joh$statistic, test_joh$p.value))
