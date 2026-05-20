library(tidyverse)
library(lubridate)


kelp <- kelp_region
sst  <- sst_quarterly
oxy <- read_csv("data_clean/oxygen_quarterly_cmems_1993_2024.csv", show_col_types = FALSE)


kelp <- kelp %>%
  select(year, quarter, mean_biomass, mean_area) %>%
  mutate(
    year = as.integer(year),
    quarter = as.integer(quarter)
  )

sst <- sst %>%
  select(year, quarter, mean_sst) %>%
  mutate(
    year = as.integer(year),
    quarter = as.integer(quarter)
  )

oxy <- oxy %>%
  select(year, quarter, mean_oxygen) %>%
  mutate(
    year = as.integer(year),
    quarter = as.integer(quarter)
  )


# SST + Kelp (1990–2024)
df_sk_1990_2024 <- kelp %>%
  left_join(sst, by = c("year", "quarter")) %>%
  drop_na(mean_area, mean_sst) %>%
  arrange(year, quarter) %>%
  mutate(t = year + (quarter - 1) / 4)

write_csv(df_sk_1990_2024, "data_clean/final_quarterly_sst_kelp_1990_2024.csv")

# SST + Kelp + Oxygen (1993–2024)
df_sko_1993_2024 <- kelp %>%
  left_join(sst, by = c("year", "quarter")) %>%
  left_join(oxy, by = c("year", "quarter")) %>%
  drop_na(mean_area, mean_sst, mean_oxygen) %>%
  arrange(year, quarter) %>%
  mutate(t = year + (quarter - 1) / 4)

write_csv(df_sko_1993_2024, "data_clean/final_quarterly_sst_kelp_oxygen_1993_2024.csv")


print(head(df_sk_1990_2024))
print(tail(df_sk_1990_2024))

print(head(df_sko_1993_2024))
print(tail(df_sko_1993_2024))

