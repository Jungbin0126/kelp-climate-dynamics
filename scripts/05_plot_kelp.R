library(tidyverse)

kelp_plot <- kelp_region %>%
  mutate(t = year + (quarter - 1) / 4)

ggplot(kelp_plot, aes(x = t, y = mean_area)) +
  geom_line() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Quarterly Mean Kelp Canopy Area — Channel Islands Region",
    x = "Year",
    y = "Mean kelp canopy area (m² canopy per 900 m² pixel)"
  ) +
  theme_classic()

ggsave("figures/kelp_canopy_trend_channel_islands.png", width = 8, height = 5, dpi = 300)

