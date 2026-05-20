# Correlation (Pearson + Spearman)
pearson <- cor.test(sst_kelp$mean_sst, sst_kelp$mean_area, method = "pearson")
spearman <- cor.test(sst_kelp$mean_sst, sst_kelp$mean_area, method = "spearman")

cat("Pearson r =", round(pearson$estimate, 3), "p =", signif(pearson$p.value, 3), "\n")
cat("Spearman rho =", round(spearman$estimate, 3), "p =", signif(spearman$p.value, 3), "\n")


# Linear regression stats (model + interpretation)
m1 <- lm(mean_area ~ mean_sst, data = sst_kelp)
summary(m1)

coef(summary(m1))
confint(m1)


