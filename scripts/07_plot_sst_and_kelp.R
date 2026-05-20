# Dual-axis time series graph

library(tidyverse)

sst_kelp <- sst_kelp %>%
  mutate(t = year + (quarter - 1) / 4)

# Scale kelp area to match SST range (for dual-axis plotting)
sst_range  <- range(sst_kelp$mean_sst, na.rm = TRUE)
kelp_range <- range(sst_kelp$mean_area, na.rm = TRUE)

scale_factor <- diff(sst_range) / diff(kelp_range)
shift_factor <- sst_range[1] - kelp_range[1] * scale_factor

sst_kelp <- sst_kelp %>%
  mutate(kelp_scaled = mean_area * scale_factor + shift_factor)

p_dual <- ggplot(sst_kelp, aes(x = t)) +
  geom_line(aes(y = mean_sst), linewidth = 0.7) +
  geom_line(aes(y = kelp_scaled), linewidth = 0.7, linetype = "dashed") +
  labs(
    title = "Quarterly SST and Kelp Canopy Area — Channel Islands Region",
    x = "Year",
    y = "SST (°C)",
    caption = "Dashed line = kelp area scaled to SST axis (use right axis for kelp units)."
  ) +
  scale_y_continuous(
    sec.axis = sec_axis(~ (. - shift_factor) / scale_factor,
                        name = "Kelp canopy area (m² canopy per 900 m² pixel)")
  ) +
  theme_classic()

print(p_dual)

ggsave("figures/dual_axis_sst_kelp.png", p_dual, width = 9, height = 5.5, dpi = 300)


p_scatter <- ggplot(sst_kelp, aes(x = mean_sst, y = mean_area)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Relationship Between SST and Kelp Canopy Area (Quarterly)",
    x = "Mean SST (°C)",
    y = "Mean kelp canopy area (m² canopy per 900 m² pixel)"
  ) +
  theme_classic()

print(p_scatter)

ggsave("figures/scatter_sst_vs_kelp_area.png", p_scatter, width = 7.5, height = 5.5, dpi = 300)

