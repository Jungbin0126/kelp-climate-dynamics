library(tidyverse)

sst_kelp <- left_join(
  kelp_region,
  sst_quarterly,
  by = c("year", "quarter")
)
sst_kelp <- sst_kelp %>% drop_na()

head(sst_kelp)

