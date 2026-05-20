library(tidyverse)
library(lubridate)
library(broom)

df <- df_sko_1993_2024 %>%
  arrange(year, quarter) %>%
  mutate(
    t = year + (quarter - 1)/4,
    sst_lag1 = lag(mean_sst, 1)   # 1 quarter lag
  )

m_o2_sst   <- lm(mean_oxygen ~ mean_sst, data = df)
m_kelp_l1  <- lm(mean_area ~ sst_lag1, data = df)  # lagged SST -> kelp
m_o2_full  <- lm(mean_oxygen ~ mean_sst + mean_area, data = df)  # kelp beyond SST

# Residual oxygen after removing SST (physics baseline)
df <- df %>%
  mutate(o2_resid = resid(lm(mean_oxygen ~ mean_sst, data = .)))

lab1 <- tidy(m_o2_sst)  %>% filter(term == "mean_sst")  %>% transmute(txt = sprintf("Slope = %.2f, p = %.2g", estimate, p.value)) %>% pull(txt)
lab2 <- tidy(m_kelp_l1) %>% filter(term == "sst_lag1")  %>% transmute(txt = sprintf("Slope = %.2f, p = %.2g", estimate, p.value)) %>% pull(txt)
lab3 <- tidy(m_o2_full) %>% filter(term == "mean_area") %>% transmute(txt = sprintf("Kelp effect (controlling SST): slope = %.3f, p = %.2g", estimate, p.value)) %>% pull(txt)

# Oxygen vs SST 
p1 <- ggplot(df, aes(mean_sst, mean_oxygen)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "A) SST vs Dissolved Oxygen (Quarterly, 1993–2024)",
    subtitle = lab1,
    x = "Mean SST (°C)",
    y = "Mean Oxygen (mmol m⁻³)"
  ) +
  theme_classic()

# Kelp vs Lagged SST 
p2 <- ggplot(df, aes(sst_lag1, mean_area)) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "B) Lagged SST (1 quarter) vs Kelp Canopy Area",
    subtitle = lab2,
    x = "SST lagged by 1 quarter (°C)",
    y = "Mean Kelp Canopy Area (m² per 900 m² pixel)"
  ) +
  theme_classic()

# Residual oxygen vs kelp (controls for SST) 
p3 <- ggplot(df, aes(mean_area, o2_resid)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "C) Oxygen Residuals (after removing SST) vs Kelp",
    subtitle = lab3,
    x = "Mean Kelp Canopy Area (m² per 900 m² pixel)",
    y = "Oxygen residual (mmol m⁻³)"
  ) +
  theme_classic()

dir.create("figures", showWarnings = FALSE)

ggsave("figures/panelA_o2_vs_sst.png", p1, width = 8, height = 5, dpi = 300)
ggsave("figures/panelB_kelp_vs_sst_lag1.png", p2, width = 8, height = 5, dpi = 300)
ggsave("figures/panelC_o2_resid_vs_kelp.png", p3, width = 8, height = 5, dpi = 300)

p1; p2; p3
