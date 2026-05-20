library(ggplot2)
library(patchwork)


corr_label <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  m <- lm(y[ok] ~ x[ok])
  s <- summary(m)
  paste0("Slope = ", round(coef(m)[2], 2), ", p = ", format.pval(s$coefficients[2,4], digits = 2))
}

yvar <- "mean_area" 
# yvar <- "kelp_scaled" 

p0 <- ggplot(sst_kelp_lag, aes(x = mean_sst, y = .data[[yvar]])) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "A) SST (same quarter)",
    subtitle = corr_label(sst_kelp_lag$mean_sst, sst_kelp_lag[[yvar]]),
    x = "Mean SST (°C), same quarter",
    y = "Mean kelp canopy area (m² per 900 m² pixel)"
  ) +
  theme_classic()

p1 <- ggplot(sst_kelp_lag, aes(x = sst_lag1, y = .data[[yvar]])) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "B) SST lagged by 1 quarter",
    subtitle = corr_label(sst_kelp_lag$sst_lag1, sst_kelp_lag[[yvar]]),
    x = "Mean SST (°C), 1 quarter earlier",
    y = "Mean kelp canopy area"
  ) +
  theme_classic()

p2 <- ggplot(sst_kelp_lag, aes(x = sst_lag2, y = .data[[yvar]])) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "C) SST lagged by 2 quarters",
    subtitle = corr_label(sst_kelp_lag$sst_lag2, sst_kelp_lag[[yvar]]),
    x = "Mean SST (°C), 2 quarters earlier",
    y = "Mean kelp canopy area"
  ) +
  theme_classic()

p3 <- ggplot(sst_kelp_lag, aes(x = sst_lag3, y = .data[[yvar]])) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "D) SST lagged by 3 quarters",
    subtitle = corr_label(sst_kelp_lag$sst_lag3, sst_kelp_lag[[yvar]]),
    x = "Mean SST (°C), 3 quarters earlier",
    y = "Mean kelp canopy area"
  ) +
  theme_classic()

fig_lags <- (p0 | p1) / (p2 | p3)
fig_lags

ggsave("figures/FigureX_LagComparison_SST_Kelp.png", fig_lags,
       width = 10, height = 7, dpi = 300)
