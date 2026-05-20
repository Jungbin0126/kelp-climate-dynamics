library(tidyverse)
library(lubridate)

# Load ERSSTv5 data
sst_raw <- read_csv(
  "data_raw/sst_ersstv5_channel_islands_monthly.csv",
  skip = 1,
  show_col_types = FALSE
)

# Rename ERDDAP columns to standard names
sst_clean <- sst_raw %>%
  rename(
    time = UTC,
    depth = m,
    lat = degrees_north,
    lon = degrees_east,
    sst = degree_C
  ) %>%
  mutate(
    time = ymd(time),
    year = year(time),
    month = month(time)
  )

# Average SST across the region
sst_region <- sst_clean %>%
  group_by(year, month) %>%
  summarise(
    mean_sst = mean(sst, na.rm = TRUE),
    .groups = "drop"
  )

head(sst_region)

ggplot(sst_region, aes(x = year + month/12, y = mean_sst)) +
  geom_line() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Monthly Mean SST — Southern California Channel Islands",
    x = "Year",
    y = "SST (°C)"
  ) +
  theme_classic()

ggsave("figures/sst_trend_channel_islands.png", width = 8, height = 5, dpi = 300)

# Quarterly data to match kelp
sst_quarterly <- sst_clean %>%
  mutate(
    quarter = quarter(time)   # 1..4
  ) %>%
  group_by(year, quarter) %>%
  summarise(
    mean_sst = mean(sst, na.rm = TRUE),
    .groups = "drop"
  )

head(sst_quarterly)

ggplot(sst_quarterly, aes(x = year + (quarter - 1)/4, y = mean_sst)) +
  geom_line() +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Quarterly Mean SST — Southern California Channel Islands",
    x = "Year",
    y = "SST (°C)"
  ) +
  theme_classic()

ggsave("figures/sst_trend_channel_islands_quarterly.png", width = 8, height = 5, dpi = 300)


