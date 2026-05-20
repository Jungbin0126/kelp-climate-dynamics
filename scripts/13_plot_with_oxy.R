library(tidyverse)
library(lubridate)

dir.create("figures", showWarnings = FALSE)

stopifnot(all(c("year","quarter","t","mean_sst","mean_area","mean_oxygen") %in% names(df_sko_1993_2024)))

df <- df_sko_1993_2024 %>%
  arrange(year, quarter)


# Oxygen time series (1993–2024)
p_o2_ts <- ggplot(df, aes(x = t, y = mean_oxygen)) +
  geom_line() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Quarterly Mean Dissolved Oxygen — Channel Islands Region (CMEMS)",
    x = "Year",
    y = "Oxygen (mmol m⁻³)"
  ) +
  theme_classic()

ggsave("figures/ts_oxygen_quarterly_1993_2024.png", p_o2_ts, width = 9, height = 5, dpi = 300)


# Oxygen vs SST
p_o2_vs_sst <- ggplot(df, aes(x = mean_sst, y = mean_oxygen)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Relationship: Dissolved Oxygen vs SST (Quarterly, 1993–2024)",
    x = "Mean SST (°C)",
    y = "Mean Oxygen (mmol m⁻³)"
  ) +
  theme_classic()

ggsave("figures/scatter_oxygen_vs_sst_1993_2024.png", p_o2_vs_sst, width = 7, height = 5, dpi = 300)

# Kelp vs Oxygen
p_kelp_vs_o2 <- ggplot(df, aes(x = mean_oxygen, y = mean_area)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Relationship: Kelp Canopy Area vs Dissolved Oxygen (Quarterly, 1993–2024)",
    x = "Mean Oxygen (mmol m⁻³)",
    y = "Mean Kelp Canopy Area (m² per 900 m² pixel)"
  ) +
  theme_classic()

ggsave("figures/scatter_kelp_vs_oxygen_1993_2024.png", p_kelp_vs_o2, width = 7, height = 5, dpi = 300)


# SST + Oxygen 
df_std <- df %>%
  transmute(
    t,
    sst_z = as.numeric(scale(mean_sst)),
    oxygen_z = as.numeric(scale(mean_oxygen))
  ) %>%
  pivot_longer(cols = c(sst_z, oxygen_z), names_to = "var", values_to = "z") %>%
  mutate(var = recode(var, sst_z = "SST (z-score)", oxygen_z = "Oxygen (z-score)"))

p_std_sst_o2 <- ggplot(df_std, aes(x = t, y = z, linetype = var)) +
  geom_line(linewidth = 0.9) +
  labs(
    title = "SST and Dissolved Oxygen Over Time (Standardized, Quarterly 1993–2024)",
    x = "Year",
    y = "Standardized value (z-score)",
    linetype = ""
  ) +
  theme_classic()

ggsave("figures/ts_standardized_sst_oxygen_1993_2024.png", p_std_sst_o2, width = 9, height = 5, dpi = 300)


# dual-axis SST + Oxygen
dual_params <- function(y1, y2) {
  a <- diff(range(y1, na.rm = TRUE)) / diff(range(y2, na.rm = TRUE))
  b <- min(y1, na.rm = TRUE) - a * min(y2, na.rm = TRUE)
  list(a = a, b = b)
}
dp <- dual_params(df$mean_sst, df$mean_oxygen)

p_dual_sst_o2 <- ggplot(df, aes(x = t)) +
  geom_line(aes(y = mean_sst), linewidth = 0.9) +
  geom_line(aes(y = dp$a * mean_oxygen + dp$b), linewidth = 0.9, linetype = "dashed") +
  scale_y_continuous(
    name = "SST (°C)",
    sec.axis = sec_axis(~ (. - dp$b) / dp$a, name = "Oxygen (mmol m⁻³)")
  ) +
  labs(
    title = "Dual-axis (visual): SST vs Dissolved Oxygen (Quarterly 1993–2024)",
    x = "Year"
  ) +
  theme_classic()

ggsave("figures/dual_sst_oxygen_1993_2024.png", p_dual_sst_o2, width = 9, height = 5, dpi = 300)


# Correlations table
corr_row <- function(x, y, label) {
  p <- cor.test(x, y, method = "pearson")
  s <- cor.test(x, y, method = "spearman")
  tibble(
    pair = label,
    n = sum(complete.cases(x, y)),
    pearson_r = unname(p$estimate),
    pearson_p = p$p.value,
    spearman_rho = unname(s$estimate),
    spearman_p = s$p.value
  )
}

corr_tbl <- bind_rows(
  corr_row(df$mean_sst, df$mean_oxygen, "SST vs Oxygen (1993–2024)"),
  corr_row(df$mean_oxygen, df$mean_area, "Oxygen vs Kelp (1993–2024)")
)

dir.create("data_clean", showWarnings = FALSE)
write_csv(corr_tbl, "data_clean/correlations_with_oxygen.csv")
print(corr_tbl)


ggplot(df_sko_1993_2024, aes(x = mean_oxygen, y = mean_area)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(
    title = "Relationship: Kelp Area vs Dissolved Oxygen (Quarterly, 1993–2024)",
    x = "Mean Dissolved Oxygen (mmol m⁻³)",
    y = "Mean Kelp Area"
  ) +
  theme_classic()

ggsave(
  "figures/scatter_kelp_vs_oxygen_1993_2024.png",
  width = 7, height = 5, dpi = 300
)



