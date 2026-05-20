library(tidyverse)

bakun_q <- read_csv("data_clean/bakun_quarterly_1990_2024.csv", show_col_types = FALSE)

df_sko_bakun_1993_2024 <- df_sko_1993_2024 %>%
  left_join(bakun_q %>% select(year, quarter, bakun_z, bakun_w), by = c("year", "quarter")) %>%
  drop_na(bakun_z) %>%
  mutate(t = year + (quarter - 1)/4)

write_csv(
  df_sko_bakun_1993_2024,
  "data_clean/final_quarterly_sst_kelp_oxygen_bakun_1993_2024.csv"
)

nrow(df_sko_bakun_1993_2024)

ggplot(df_sko_bakun_1993_2024, aes(t, bakun_z)) +
  geom_line() +
  labs(
    title = "Quarterly Upwelling (Bakun Index, standardized) — Channel Islands Region",
    x = "Year",
    y = "Bakun Upwelling Index (z-score)"
  ) +
  theme_classic()

ggsave("figures/bakun_timeseries_z.png", width = 8, height = 4.5, dpi = 300)

# Upwelling → SST (should be NEGATIVE)
ggplot(df_sko_bakun_1993_2024, aes(bakun_z, mean_sst)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Upwelling vs SST (Quarterly, 1993–2024)",
    x = "Upwelling (Bakun z-score)",
    y = "Mean SST (°C)"
  ) +
  theme_classic()

ggsave("figures/bakun_vs_sst.png", width = 7, height = 5, dpi = 300)


# Upwelling → Kelp (often POSITIVE)
ggplot(df_sko_bakun_1993_2024, aes(bakun_z, mean_area)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Upwelling vs Kelp Canopy Area (Quarterly, 1993–2024)",
    x = "Upwelling (Bakun z-score)",
    y = "Mean kelp canopy area"
  ) +
  theme_classic()

ggsave("figures/bakun_vs_kelp.png", width = 7, height = 5, dpi = 300)


# Upwelling → Oxygen after removing SST
m_o2_sst <- lm(mean_oxygen ~ mean_sst, data = df_sko_bakun_1993_2024)
df_sko_bakun_1993_2024 <- df_sko_bakun_1993_2024 %>%
  mutate(o2_resid = resid(m_o2_sst))

ggplot(df_sko_bakun_1993_2024, aes(bakun_z, o2_resid)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Upwelling vs Oxygen Residuals (SST Controlled)",
    x = "Upwelling (Bakun z-score)",
    y = "Oxygen residual (mmol m⁻³)"
  ) +
  theme_classic()

ggsave("figures/bakun_vs_oxygen_residual.png", width = 7, height = 5, dpi = 300)


library(tidyverse)
library(patchwork)

pA <- ggplot(sst_clean, aes(x = year, y = sst)) +
  geom_line(linewidth = 0.4, color = "black", alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE,
              color = "#1f78b4", linewidth = 1.2) +
  scale_x_continuous(breaks = seq(1990, 2025, by = 5)) +
  labs(
    title = "A) Quarterly Mean Sea Surface Temperature",
    y = "SST (°C)",
    x = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

pB <- ggplot(bakun_q, aes(x = year, y = bakun_z)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray50", linewidth = 0.6) +
  geom_line(linewidth = 0.4, color = "black", alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE,
              color = "#1f78b4", linewidth = 1.2) +
  scale_x_continuous(breaks = seq(1990, 2025, by = 5)) +
  labs(
    title = "B) Bakun Upwelling Index (Standardized)",
    y = "Bakun Upwelling (z-score)",
    x = "Year"
  ) +
  theme_classic(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

# Combine (shared x visually, stacked)
fig1 <- pA / pB + plot_layout(heights = c(1, 1))

# Save
ggsave("figures/Figure1_SST_Upwelling.png", fig1, width = 10, height = 7, dpi = 300)
fig1


